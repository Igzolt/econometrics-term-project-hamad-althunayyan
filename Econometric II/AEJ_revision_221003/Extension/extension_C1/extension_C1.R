###############################################################################
# Extension C1: Welfare Analysis and Personalized Pricing
#
# Asks: Does ML-based personalized pricing make consumers better or worse off?
# The paper reports 29% revenue gain but never computes consumer surplus.
#
# Approach:
#   1. Average ML predictions across CV iterations → 4,400 obs
#   2. For each subject-item pair (1,100), fit logistic demand curve
#      through 4 (price, P_hat) points
#   3. Compute revenue-maximizing prices under 3 regimes:
#      (a) Uniform pricing (one price for all)
#      (b) BDM-personalized (individual prices from BDM predictions)
#      (c) ML-personalized  (individual prices from RF/XGBoost predictions)
#   4. Compute consumer surplus, seller revenue, total welfare
#   5. Distributional analysis by difficulty group and consistency tercile
#
# Usage: Rscript extensionC1_welfare.R <ext_dir>
#   ext_dir must contain master_predictions.csv or master_predictions_xgb.csv
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_C1", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(dplyr)
library(ggplot2)
library(reshape2)

cat("=== Extension C1: Welfare Analysis ===\n")

# ---- Load data ----
master_file <- file.path(ext_dir, "master_predictions_xgb.csv")
if (!file.exists(master_file)) {
  master_file <- file.path(ext_dir, "master_predictions.csv")
}
df <- read.csv(master_file)
cat(sprintf("  Loaded %d observations (across %d CV iterations)\n",
            nrow(df), length(unique(df$iter))))

has_xgb <- "pred_xgb_WO" %in% names(df)

# ====================================================================
# 1. AVERAGE PREDICTIONS ACROSS CV ITERATIONS
# ====================================================================
# Each (subj_idx, item_id, price) appears in multiple CV hold-out sets.
# Average predictions across iterations to get one P_hat per observation.

cat("\n", strrep("=", 70), "\n")
cat("1. AVERAGING PREDICTIONS ACROSS CV ITERATIONS\n")
cat(strrep("=", 70), "\n")

pred_cols_avg <- c("pred_BDM", "pred_lasso_WO", "pred_rf_WO")
if (has_xgb) pred_cols_avg <- c(pred_cols_avg, "pred_xgb_WO")

avg_df <- df %>%
  group_by(subj_idx, item_id, price) %>%
  summarise(
    response_buy = first(response_buy),  # same across iterations
    wtp          = first(wtp),
    surplus      = first(surplus),
    abs_surplus  = first(abs_surplus),
    surplus_bin  = first(surplus_bin),
    consistency_tercile = first(consistency_tercile),
    subj_BDM_MSE = first(subj_BDM_MSE),
    across(all_of(pred_cols_avg), ~ mean(., na.rm = TRUE)),
    n_iters = n(),
    .groups = "drop"
  )

cat(sprintf("  Averaged to %d unique observations (from %d)\n",
            nrow(avg_df), nrow(df)))
cat(sprintf("  Subject-item pairs: %d\n",
            nrow(avg_df %>% distinct(subj_idx, item_id))))
cat(sprintf("  Mean iterations per obs: %.1f\n", mean(avg_df$n_iters)))

# ====================================================================
# 2. FIT INDIVIDUAL DEMAND CURVES
# ====================================================================
# For each subject-item pair, fit logistic demand:
#   P(buy) = 1 / (1 + exp(-(alpha + beta * price)))
# Using the 4 observed (price, P_hat) pairs.
# Fit separate curves for BDM and ML predictions.

cat("\n", strrep("=", 70), "\n")
cat("2. FITTING INDIVIDUAL DEMAND CURVES\n")
cat(strrep("=", 70), "\n")

# Price grid for optimization and integration
price_grid <- seq(0.25, 6.00, by = 0.05)

fit_logistic_demand <- function(prices, probs) {
  # Fit logistic: logit(P) = alpha + beta * price
  # Use weighted NLS on logit scale, handling boundary probs
  probs <- pmax(pmin(probs, 0.999), 0.001)
  logit_p <- log(probs / (1 - probs))

  # Simple OLS on logit scale (robust, fast)
  fit <- tryCatch({
    lm(logit_p ~ prices)
  }, error = function(e) NULL)

  if (is.null(fit)) return(list(alpha = 0, beta = 0, valid = FALSE))

  alpha <- coef(fit)[1]
  beta  <- coef(fit)[2]

  # Demand should be decreasing in price (beta < 0)
  # If not, flag but keep (some subject-items may have flat demand)
  list(alpha = unname(alpha), beta = unname(beta),
       valid = TRUE, decreasing = (beta < 0))
}

predict_demand <- function(alpha, beta, p) {
  1 / (1 + exp(-(alpha + beta * p)))
}

# Compute consumer surplus via numerical integration
# CS = integral from p* to p_max of P(buy|p) dp
compute_cs <- function(alpha, beta, p_star, p_max = 8.0, n_grid = 200) {
  if (p_star >= p_max) return(0)
  p_seq <- seq(p_star, p_max, length.out = n_grid)
  dp <- p_seq[2] - p_seq[1]
  probs <- predict_demand(alpha, beta, p_seq)
  # Trapezoidal rule
  cs <- sum((probs[-n_grid] + probs[-1]) / 2 * dp)
  return(cs)
}

# Fit demand curves for each model
models_to_fit <- list(
  list(name = "BDM",   col = "pred_BDM"),
  list(name = "RF",    col = "pred_rf_WO"),
  list(name = "LASSO", col = "pred_lasso_WO")
)
if (has_xgb) {
  models_to_fit[[length(models_to_fit) + 1]] <- list(name = "XGBoost", col = "pred_xgb_WO")
}

# For each subject-item pair, fit demand curves and compute welfare
pairs <- avg_df %>% distinct(subj_idx, item_id)
n_pairs <- nrow(pairs)
cat(sprintf("  Fitting demand curves for %d subject-item pairs...\n", n_pairs))

welfare_list <- list()
demand_params <- list()

for (pi in 1:n_pairs) {
  si <- pairs$subj_idx[pi]
  ii <- pairs$item_id[pi]
  obs <- avg_df %>% filter(subj_idx == si, item_id == ii) %>% arrange(price)

  if (nrow(obs) < 3) next  # need at least 3 prices

  row <- data.frame(
    subj_idx = si, item_id = ii,
    wtp = obs$wtp[1],
    surplus_bin = obs$surplus_bin[1],
    consistency_tercile = obs$consistency_tercile[1],
    subj_BDM_MSE = obs$subj_BDM_MSE[1],
    actual_buy_rate = mean(obs$response_buy),
    stringsAsFactors = FALSE
  )

  for (m in models_to_fit) {
    probs <- obs[[m$col]]
    fit <- fit_logistic_demand(obs$price, probs)

    if (!fit$valid) {
      row[[paste0("alpha_", m$name)]]   <- NA
      row[[paste0("beta_", m$name)]]    <- NA
      row[[paste0("p_star_", m$name)]]  <- NA
      row[[paste0("revenue_", m$name)]] <- NA
      row[[paste0("cs_", m$name)]]      <- NA
      row[[paste0("welfare_", m$name)]] <- NA
      next
    }

    row[[paste0("alpha_", m$name)]] <- fit$alpha
    row[[paste0("beta_", m$name)]]  <- fit$beta

    # Revenue-maximizing price: max p * P(buy|p) over price grid
    expected_rev <- price_grid * predict_demand(fit$alpha, fit$beta, price_grid)
    best_idx <- which.max(expected_rev)
    p_star <- price_grid[best_idx]
    max_rev <- expected_rev[best_idx]

    # Consumer surplus at optimal price
    cs <- compute_cs(fit$alpha, fit$beta, p_star)

    row[[paste0("p_star_", m$name)]]  <- p_star
    row[[paste0("revenue_", m$name)]] <- max_rev
    row[[paste0("cs_", m$name)]]      <- cs
    row[[paste0("welfare_", m$name)]] <- max_rev + cs
  }

  welfare_list[[pi]] <- row
}

welfare_df <- do.call(rbind, welfare_list)
cat(sprintf("  Fitted %d pairs successfully\n", nrow(welfare_df)))

# Add difficulty groups
welfare_df$close_call   <- as.integer(welfare_df$surplus_bin == "Close-call")
welfare_df$inconsistent <- as.integer(welfare_df$consistency_tercile == "Low-consistency")
welfare_df$difficulty <- ifelse(
  welfare_df$close_call == 1 & welfare_df$inconsistent == 1, "Hard",
  ifelse(welfare_df$close_call == 1 & welfare_df$inconsistent == 0, "Medium-Hard",
  ifelse(welfare_df$close_call == 0 & welfare_df$inconsistent == 1, "Medium-Easy",
         "Easy")))
welfare_df$difficulty <- factor(welfare_df$difficulty,
  levels = c("Easy", "Medium-Easy", "Medium-Hard", "Hard"))

# ====================================================================
# 3. UNIFORM PRICING BASELINE
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("3. COMPUTING UNIFORM PRICING BASELINE\n")
cat(strrep("=", 70), "\n")

# Uniform pricing: one price for all consumers
# Use actual buy rates at each price to find revenue-maximizing uniform price
actual_by_price <- avg_df %>%
  group_by(price) %>%
  summarise(buy_rate = mean(response_buy), n = n(), .groups = "drop")
actual_by_price$revenue <- actual_by_price$price * actual_by_price$buy_rate

cat("  Actual buy rates by price:\n")
print(as.data.frame(actual_by_price))

# Best uniform price (from observed prices)
best_uniform <- actual_by_price$price[which.max(actual_by_price$revenue)]
cat(sprintf("  Revenue-maximizing uniform price: $%.2f\n", best_uniform))

# Compute uniform welfare: every consumer faces best_uniform price
# Use RF demand curves to evaluate P(buy) at the uniform price
focal_model <- if (has_xgb) "XGBoost" else "RF"

welfare_df$pred_at_uniform <- predict_demand(
  welfare_df[[paste0("alpha_", focal_model)]],
  welfare_df[[paste0("beta_", focal_model)]],
  best_uniform
)
welfare_df$revenue_uniform <- best_uniform * welfare_df$pred_at_uniform
welfare_df$cs_uniform <- mapply(
  compute_cs,
  welfare_df[[paste0("alpha_", focal_model)]],
  welfare_df[[paste0("beta_", focal_model)]],
  MoreArgs = list(p_star = best_uniform)
)
welfare_df$welfare_uniform <- welfare_df$revenue_uniform + welfare_df$cs_uniform

# ====================================================================
# 4. AGGREGATE WELFARE COMPARISON
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("4. WELFARE COMPARISON ACROSS PRICING REGIMES\n")
cat(strrep("=", 70), "\n")

# Remove rows with NA welfare
valid <- complete.cases(
  welfare_df$revenue_uniform,
  welfare_df$revenue_BDM,
  welfare_df[[paste0("revenue_", focal_model)]]
)
wf <- welfare_df[valid, ]
cat(sprintf("  Valid pairs for comparison: %d / %d\n", sum(valid), nrow(welfare_df)))

# Aggregate welfare
welfare_summary <- data.frame(
  Regime = c("Uniform", "BDM-Personalized", paste0(focal_model, "-Personalized")),
  Mean_Revenue = c(
    mean(wf$revenue_uniform),
    mean(wf$revenue_BDM),
    mean(wf[[paste0("revenue_", focal_model)]])
  ),
  Mean_CS = c(
    mean(wf$cs_uniform),
    mean(wf$cs_BDM),
    mean(wf[[paste0("cs_", focal_model)]])
  ),
  Mean_Welfare = c(
    mean(wf$welfare_uniform),
    mean(wf$welfare_BDM),
    mean(wf[[paste0("welfare_", focal_model)]])
  ),
  Mean_Price = c(
    best_uniform,
    mean(wf$p_star_BDM, na.rm = TRUE),
    mean(wf[[paste0("p_star_", focal_model)]], na.rm = TRUE)
  )
)

# Percentage changes relative to BDM
welfare_summary$Rev_vs_BDM_pct <- (welfare_summary$Mean_Revenue / welfare_summary$Mean_Revenue[2] - 1) * 100
welfare_summary$CS_vs_BDM_pct  <- (welfare_summary$Mean_CS / welfare_summary$Mean_CS[2] - 1) * 100
welfare_summary$W_vs_BDM_pct   <- (welfare_summary$Mean_Welfare / welfare_summary$Mean_Welfare[2] - 1) * 100

cat("\n  === KEY TABLE: Welfare Comparison ===\n\n")
print(welfare_summary, digits = 4)

# Identify win-win vs rent extraction
ml_rev_change <- welfare_summary$Mean_Revenue[3] - welfare_summary$Mean_Revenue[2]
ml_cs_change  <- welfare_summary$Mean_CS[3] - welfare_summary$Mean_CS[2]

cat("\n  --- Welfare Interpretation ---\n")
if (ml_rev_change > 0 && ml_cs_change > 0) {
  cat("  RESULT: WIN-WIN. ML pricing increases BOTH revenue AND consumer surplus.\n")
  cat("  The revenue gain comes from correcting BDM's understatement bias,\n")
  cat("  enabling efficient trades that BDM incorrectly blocks (Pareto improvement).\n")
} else if (ml_rev_change > 0 && ml_cs_change < 0) {
  cat("  RESULT: RENT EXTRACTION. ML pricing increases revenue but reduces consumer surplus.\n")
  cat("  The revenue gain comes from more precise price discrimination.\n")
} else if (ml_rev_change > 0 && abs(ml_cs_change) < 0.001) {
  cat("  RESULT: NEUTRAL FOR CONSUMERS. ML pricing increases revenue with negligible CS change.\n")
} else {
  cat(sprintf("  RESULT: Revenue change = %.4f, CS change = %.4f\n", ml_rev_change, ml_cs_change))
}

# ====================================================================
# 5. DISTRIBUTIONAL ANALYSIS
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("5. DISTRIBUTIONAL ANALYSIS\n")
cat(strrep("=", 70), "\n")

# Who gains and who loses?
wf$cs_change_ml_vs_bdm <- wf[[paste0("cs_", focal_model)]] - wf$cs_BDM
wf$rev_change_ml_vs_bdm <- wf[[paste0("revenue_", focal_model)]] - wf$revenue_BDM
wf$welfare_change_ml_vs_bdm <- wf[[paste0("welfare_", focal_model)]] - wf$welfare_BDM

pct_cs_gain <- mean(wf$cs_change_ml_vs_bdm > 0.001) * 100
pct_cs_lose <- mean(wf$cs_change_ml_vs_bdm < -0.001) * 100
pct_cs_same <- 100 - pct_cs_gain - pct_cs_lose

cat(sprintf("\n  Consumer surplus changes (ML vs BDM pricing):\n"))
cat(sprintf("    Consumers who GAIN surplus:  %.1f%%\n", pct_cs_gain))
cat(sprintf("    Consumers who LOSE surplus:  %.1f%%\n", pct_cs_lose))
cat(sprintf("    Approximately unchanged:     %.1f%%\n", pct_cs_same))
cat(sprintf("    Mean CS change: $%.4f\n", mean(wf$cs_change_ml_vs_bdm)))
cat(sprintf("    Median CS change: $%.4f\n", median(wf$cs_change_ml_vs_bdm)))

# --- Figure 1: Distribution of CS changes ---
pdf(file.path(out_dir, "fig_C1_cs_change_distribution.pdf"), width = 8, height = 5)
ggplot(wf, aes(x = cs_change_ml_vs_bdm)) +
  geom_histogram(bins = 50, fill = "steelblue", color = "white", alpha = 0.8) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", linewidth = 1) +
  geom_vline(xintercept = mean(wf$cs_change_ml_vs_bdm),
             linetype = "solid", color = "darkred", linewidth = 1) +
  annotate("text", x = mean(wf$cs_change_ml_vs_bdm), y = Inf,
           label = sprintf("Mean = $%.3f", mean(wf$cs_change_ml_vs_bdm)),
           vjust = 2, hjust = -0.1, color = "darkred", size = 4) +
  labs(title = "Distribution of Consumer Surplus Changes Under ML Pricing",
       subtitle = sprintf("ML vs BDM pricing. %.0f%% gain, %.0f%% lose, %.0f%% unchanged",
                           pct_cs_gain, pct_cs_lose, pct_cs_same),
       x = "Change in Consumer Surplus ($)",
       y = "Number of Subject-Item Pairs") +
  theme_minimal(base_size = 12)
dev.off()

# ====================================================================
# 6. WELFARE BY DIFFICULTY GROUP (Extension 6 connection)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("6. WELFARE BY DIFFICULTY GROUP (Extension 6)\n")
cat(strrep("=", 70), "\n")

welfare_by_diff <- wf %>%
  filter(!is.na(difficulty)) %>%
  group_by(difficulty) %>%
  summarise(
    n_pairs = n(),
    mean_rev_BDM   = mean(revenue_BDM),
    mean_rev_ML    = mean(.data[[paste0("revenue_", focal_model)]]),
    mean_cs_BDM    = mean(cs_BDM),
    mean_cs_ML     = mean(.data[[paste0("cs_", focal_model)]]),
    mean_welfare_BDM = mean(welfare_BDM),
    mean_welfare_ML  = mean(.data[[paste0("welfare_", focal_model)]]),
    rev_change_pct = (mean_rev_ML / mean_rev_BDM - 1) * 100,
    cs_change_pct  = (mean_cs_ML / mean_cs_BDM - 1) * 100,
    pct_cs_gain    = mean(cs_change_ml_vs_bdm > 0.001) * 100,
    pct_cs_lose    = mean(cs_change_ml_vs_bdm < -0.001) * 100,
    .groups = "drop"
  )

cat("\n  Welfare by Difficulty Group:\n")
print(as.data.frame(welfare_by_diff))

# --- Figure 2: Revenue and CS change by difficulty ---
diff_long <- welfare_by_diff %>%
  select(difficulty, rev_change_pct, cs_change_pct) %>%
  melt(id.vars = "difficulty", variable.name = "Component", value.name = "Pct_Change")
diff_long$Component <- gsub("rev_change_pct", "Revenue", diff_long$Component)
diff_long$Component <- gsub("cs_change_pct", "Consumer Surplus", diff_long$Component)

pdf(file.path(out_dir, "fig_C1_welfare_by_difficulty.pdf"), width = 9, height = 5)
ggplot(diff_long, aes(x = difficulty, y = Pct_Change, fill = Component)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(values = c("Revenue" = "coral", "Consumer Surplus" = "steelblue")) +
  labs(title = "Welfare Effects of ML Pricing Across the Difficulty Staircase",
       subtitle = "Percentage change relative to BDM-personalized pricing",
       x = "Estimation Difficulty (from Extension 6)",
       y = "% Change (ML vs BDM Pricing)",
       fill = "") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# 7. WELFARE BY CONSISTENCY TERCILE (Extension 2 connection)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("7. WELFARE BY CONSUMER CONSISTENCY (Extension 2)\n")
cat(strrep("=", 70), "\n")

welfare_by_consist <- wf %>%
  group_by(consistency_tercile) %>%
  summarise(
    n_pairs = n(),
    mean_rev_BDM   = mean(revenue_BDM),
    mean_rev_ML    = mean(.data[[paste0("revenue_", focal_model)]]),
    mean_cs_BDM    = mean(cs_BDM),
    mean_cs_ML     = mean(.data[[paste0("cs_", focal_model)]]),
    rev_change_pct = (mean_rev_ML / mean_rev_BDM - 1) * 100,
    cs_change_pct  = (mean_cs_ML / mean_cs_BDM - 1) * 100,
    mean_cs_change = mean(cs_change_ml_vs_bdm),
    pct_cs_gain    = mean(cs_change_ml_vs_bdm > 0.001) * 100,
    .groups = "drop"
  )

cat("\n  Welfare by Consumer Consistency:\n")
print(as.data.frame(welfare_by_consist))

# --- Figure 3: CS change vs subject BDM_MSE ---
pdf(file.path(out_dir, "fig_C1_cs_change_vs_consistency.pdf"), width = 8, height = 5)
ggplot(wf, aes(x = subj_BDM_MSE, y = cs_change_ml_vs_bdm,
               color = difficulty)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_smooth(aes(group = 1), method = "loess", color = "black",
              linewidth = 1, se = TRUE) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Who Benefits from ML Pricing?",
       subtitle = "Consumer surplus change vs. consumer inconsistency (higher = more inconsistent)",
       x = "Subject BDM MSE (higher = more inconsistent)",
       y = "Change in Consumer Surplus ($, ML vs BDM)",
       color = "Difficulty") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# 8. ALLOCATIVE EFFICIENCY DECOMPOSITION
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("8. ALLOCATIVE EFFICIENCY DECOMPOSITION\n")
cat(strrep("=", 70), "\n")

# Decompose total welfare change into:
#   (a) Allocative efficiency: trades enabled/prevented by pricing change
#   (b) Surplus redistribution: transfer between consumer and firm

# Using the actual buy rates as ground truth:
# A trade is "efficient" if consumer values item > cost (assume cost = 0)
# So any purchase is efficient (consumer gets positive surplus)
# Under BDM pricing: some efficient trades blocked (understatement → price too high)
# Under ML pricing: fewer trades blocked (if ML corrects bias)

# For each pair: does ML pricing enable a trade that BDM blocks?
# Approximate: if ML price < BDM price AND consumer would buy → ML enables trade
wf$ml_enables_trade <- (wf[[paste0("p_star_", focal_model)]] < wf$p_star_BDM)
wf$bdm_enables_trade <- (wf$p_star_BDM < wf[[paste0("p_star_", focal_model)]])

cat(sprintf("\n  ML sets LOWER price than BDM in %.1f%% of cases\n",
            mean(wf$ml_enables_trade) * 100))
cat(sprintf("  ML sets HIGHER price than BDM in %.1f%% of cases\n",
            mean(wf$bdm_enables_trade) * 100))
cat(sprintf("  Price difference: ML - BDM = $%.3f (mean)\n",
            mean(wf[[paste0("p_star_", focal_model)]] - wf$p_star_BDM, na.rm = TRUE)))

# Total welfare change decomposition
total_welfare_change <- mean(wf$welfare_change_ml_vs_bdm)
rev_component <- mean(wf$rev_change_ml_vs_bdm)
cs_component <- mean(wf$cs_change_ml_vs_bdm)

decomp <- data.frame(
  Component = c("Revenue change (firm gain)", "CS change (consumer gain/loss)",
                "Total welfare change"),
  Value = c(rev_component, cs_component, total_welfare_change),
  Pct_of_Total = c(rev_component / total_welfare_change * 100,
                    cs_component / total_welfare_change * 100, 100)
)
cat("\n  Welfare Change Decomposition:\n")
print(decomp, digits = 4)

# ====================================================================
# 9. INEQUALITY ANALYSIS
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("9. INEQUALITY IN CONSUMER SURPLUS\n")
cat(strrep("=", 70), "\n")

# Gini coefficient
gini <- function(x) {
  x <- x[x >= 0]  # CS should be non-negative
  if (length(x) <= 1 || sum(x) == 0) return(0)
  n <- length(x)
  x <- sort(x)
  g <- sum((2 * seq_along(x) - n - 1) * x) / (n * sum(x))
  return(g)
}

gini_uniform <- gini(wf$cs_uniform)
gini_bdm     <- gini(wf$cs_BDM)
gini_ml      <- gini(wf[[paste0("cs_", focal_model)]])

cat(sprintf("  Gini coefficient of consumer surplus:\n"))
cat(sprintf("    Uniform pricing:  %.4f\n", gini_uniform))
cat(sprintf("    BDM pricing:      %.4f\n", gini_bdm))
cat(sprintf("    ML pricing:       %.4f\n", gini_ml))

if (gini_ml > gini_bdm) {
  cat("  -> ML pricing INCREASES inequality in consumer surplus.\n")
} else {
  cat("  -> ML pricing DECREASES inequality in consumer surplus.\n")
}

# ====================================================================
# 10. SAVE ALL OUTPUTS
# ====================================================================

write.csv(welfare_summary, file.path(out_dir, "table_welfare_comparison.csv"),
          row.names = FALSE)
write.csv(as.data.frame(welfare_by_diff),
          file.path(out_dir, "table_welfare_by_difficulty.csv"), row.names = FALSE)
write.csv(as.data.frame(welfare_by_consist),
          file.path(out_dir, "table_welfare_by_consistency.csv"), row.names = FALSE)
write.csv(decomp, file.path(out_dir, "table_welfare_decomposition.csv"),
          row.names = FALSE)
write.csv(wf, file.path(out_dir, "welfare_by_pair.csv"), row.names = FALSE)

sink(file.path(out_dir, "full_output.txt"))
cat("=== EXTENSION C1: WELFARE ANALYSIS ===\n\n")
cat("Welfare Comparison Across Pricing Regimes:\n")
print(welfare_summary, digits = 4)
cat("\nWelfare by Difficulty Group:\n")
print(as.data.frame(welfare_by_diff), digits = 4)
cat("\nWelfare by Consumer Consistency:\n")
print(as.data.frame(welfare_by_consist), digits = 4)
cat("\nDecomposition:\n")
print(decomp, digits = 4)
cat(sprintf("\nGini: Uniform=%.4f, BDM=%.4f, ML=%.4f\n",
            gini_uniform, gini_bdm, gini_ml))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension C1 Complete ===\n")
