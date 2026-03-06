###############################################################################
# Extension C2: Double/Debiased ML for Causal Price Elasticity
#
# Transforms the paper from pure prediction to causal inference.
# Estimates the causal effect of price on purchase using DML,
# which allows flexible ML for nuisance functions while producing
# sqrt(N)-consistent, asymptotically normal estimates of theta.
#
# Model: Purchase_i = theta * Price_i + g(WTP_i, 2AFC_i, Subject_i, Item_i) + eps_i
#
# Implementation uses manual cross-fitted DML (Chernozhukov et al. 2018)
# to avoid package version issues on Sol cluster.
#
# Usage: Rscript extensionC2_dml.R <ext_dir>
#   ext_dir must contain master_predictions.csv or master_predictions_xgb.csv
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_C2", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(dplyr)
library(ggplot2)
library(glmnet)

# Try to load randomForest and xgboost; fallback gracefully
has_rf  <- requireNamespace("randomForest", quietly = TRUE)
has_xgb <- requireNamespace("xgboost", quietly = TRUE)
if (has_rf)  library(randomForest)
if (has_xgb) library(xgboost)

cat("=== Extension C2: Double/Debiased ML for Causal Price Elasticity ===\n")
cat(sprintf("  randomForest available: %s\n", has_rf))
cat(sprintf("  xgboost available: %s\n", has_xgb))

# ---- Load data ----
master_file <- file.path(ext_dir, "master_predictions_xgb.csv")
if (!file.exists(master_file)) {
  master_file <- file.path(ext_dir, "master_predictions.csv")
}
df <- read.csv(master_file)
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# ====================================================================
# 1. PREPARE DATA FOR DML
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("1. DATA PREPARATION\n")
cat(strrep("=", 70), "\n")

# Average across CV iterations to get one observation per (subj, item, price)
avg_df <- df %>%
  group_by(subj_idx, item_id, price) %>%
  summarise(
    response_buy = first(response_buy),
    wtp          = first(wtp),
    surplus      = first(surplus),
    abs_surplus  = first(abs_surplus),
    surplus_bin  = first(surplus_bin),
    consistency_tercile = first(consistency_tercile),
    subj_BDM_MSE = first(subj_BDM_MSE),
    .groups = "drop"
  )

cat(sprintf("  Unique observations: %d\n", nrow(avg_df)))
cat(sprintf("  Subjects: %d, Items: %d, Prices: %d\n",
            length(unique(avg_df$subj_idx)),
            length(unique(avg_df$item_id)),
            length(unique(avg_df$price))))

# Outcome and treatment
Y <- avg_df$response_buy   # Binary: did they buy?
D <- avg_df$price           # Treatment: price faced

# Controls (nuisance variables)
# Create feature matrix from WTP + subject/item characteristics
X <- model.matrix(~ wtp + subj_BDM_MSE + factor(subj_idx) + factor(item_id) - 1,
                  data = avg_df)

cat(sprintf("  Y (purchase): mean = %.3f\n", mean(Y)))
cat(sprintf("  D (price): range [%.2f, %.2f], mean = %.2f\n",
            min(D), max(D), mean(D)))
cat(sprintf("  X (controls): %d columns\n", ncol(X)))

N <- length(Y)

# ====================================================================
# 2. NAIVE ESTIMATES (for comparison)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("2. NAIVE ESTIMATES (benchmarks)\n")
cat(strrep("=", 70), "\n")

# (a) OLS: Y = a + theta*D + eps
ols_simple <- lm(Y ~ D)
theta_ols <- coef(ols_simple)["D"]
se_ols    <- summary(ols_simple)$coefficients["D", "Std. Error"]
cat(sprintf("  OLS (no controls):     theta = %.4f (SE = %.4f)\n", theta_ols, se_ols))

# (b) OLS with WTP control
ols_wtp <- lm(Y ~ D + avg_df$wtp)
theta_ols_wtp <- coef(ols_wtp)["D"]
se_ols_wtp    <- summary(ols_wtp)$coefficients["D", "Std. Error"]
cat(sprintf("  OLS + WTP:             theta = %.4f (SE = %.4f)\n", theta_ols_wtp, se_ols_wtp))

# (c) OLS with subject + item FE
ols_fe <- lm(Y ~ D + factor(avg_df$subj_idx) + factor(avg_df$item_id))
theta_ols_fe <- coef(ols_fe)["D"]
se_ols_fe    <- summary(ols_fe)$coefficients["D", "Std. Error"]
cat(sprintf("  OLS + FE:              theta = %.4f (SE = %.4f)\n", theta_ols_fe, se_ols_fe))

# (d) Logit
logit_fit <- glm(Y ~ D, family = binomial)
theta_logit <- coef(logit_fit)["D"]
se_logit    <- summary(logit_fit)$coefficients["D", "Std. Error"]
# Convert to marginal effect at the mean
p_bar <- mean(Y)
mfx_logit <- theta_logit * p_bar * (1 - p_bar)
cat(sprintf("  Logit (coef):          theta = %.4f (SE = %.4f)\n", theta_logit, se_logit))
cat(sprintf("  Logit (marginal fx):   dP/dPrice = %.4f\n", mfx_logit))

# ====================================================================
# 3. CROSS-FITTED DML IMPLEMENTATION
# ====================================================================
#
# DML procedure (Chernozhukov et al. 2018):
#   Step 1: K-fold split
#   Step 2: For each fold k:
#     (a) On data EXCLUDING fold k, estimate:
#         - m(X) = E[Y|X]  (nuisance: outcome model)
#         - e(X) = E[D|X]  (nuisance: treatment model)
#     (b) On fold k, compute residuals:
#         - Y_tilde = Y - m_hat(X)
#         - D_tilde = D - e_hat(X)
#   Step 3: theta_hat = sum(D_tilde * Y_tilde) / sum(D_tilde * D_tilde)
#   Step 4: SE via influence function
#
# Key insight: prices are experimentally assigned (random within subject),
# so e(X) = E[D|X] should be approximately constant. DML still helps
# because g(X) is nonlinear — the logit coefficient on D is biased
# if g(X) is misspecified (and we know it is: RF beats logit).
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("3. CROSS-FITTED DML\n")
cat(strrep("=", 70), "\n")

run_dml <- function(Y, D, X, K = 5, learner = "lasso", seed = 42) {
  set.seed(seed)
  N <- length(Y)

  # K-fold split
  fold_id <- sample(rep(1:K, length.out = N))

  Y_tilde <- numeric(N)
  D_tilde <- numeric(N)

  for (k in 1:K) {
    train_idx <- which(fold_id != k)
    test_idx  <- which(fold_id == k)

    X_train <- X[train_idx, , drop = FALSE]
    X_test  <- X[test_idx, , drop = FALSE]
    Y_train <- Y[train_idx]
    D_train <- D[train_idx]

    if (learner == "lasso") {
      # LASSO for E[Y|X]
      cv_y <- cv.glmnet(X_train, Y_train, family = "gaussian",
                          alpha = 1, nfolds = 5)
      m_hat <- predict(cv_y, X_test, s = "lambda.min")[, 1]

      # LASSO for E[D|X]
      cv_d <- cv.glmnet(X_train, D_train, family = "gaussian",
                          alpha = 1, nfolds = 5)
      e_hat <- predict(cv_d, X_test, s = "lambda.min")[, 1]

    } else if (learner == "rf" && has_rf) {
      # Random Forest for E[Y|X]
      rf_y <- randomForest(X_train, Y_train, ntree = 500,
                            nodesize = max(5, N %/% 100))
      m_hat <- predict(rf_y, X_test)

      # Random Forest for E[D|X]
      rf_d <- randomForest(X_train, D_train, ntree = 500,
                            nodesize = max(5, N %/% 100))
      e_hat <- predict(rf_d, X_test)

    } else if (learner == "xgboost" && has_xgb) {
      # XGBoost for E[Y|X]
      dtrain_y <- xgb.DMatrix(data = X_train, label = Y_train)
      dtest_y  <- xgb.DMatrix(data = X_test)
      xgb_y <- xgb.train(
        params = list(objective = "reg:squarederror", max_depth = 4,
                       eta = 0.1, subsample = 0.8, colsample_bytree = 0.8,
                       nthread = 1),
        data = dtrain_y, nrounds = 200, verbose = 0
      )
      m_hat <- predict(xgb_y, dtest_y)

      # XGBoost for E[D|X]
      dtrain_d <- xgb.DMatrix(data = X_train, label = D_train)
      dtest_d  <- xgb.DMatrix(data = X_test)
      xgb_d <- xgb.train(
        params = list(objective = "reg:squarederror", max_depth = 4,
                       eta = 0.1, subsample = 0.8, colsample_bytree = 0.8,
                       nthread = 1),
        data = dtrain_d, nrounds = 200, verbose = 0
      )
      e_hat <- predict(xgb_d, dtest_d)

    } else {
      # Fallback: OLS
      fit_y <- lm(Y_train ~ X_train)
      m_hat <- predict(fit_y, newdata = data.frame(X_train = X_test))
      if (any(is.na(m_hat))) m_hat <- rep(mean(Y_train), length(test_idx))

      fit_d <- lm(D_train ~ X_train)
      e_hat <- predict(fit_d, newdata = data.frame(X_train = X_test))
      if (any(is.na(e_hat))) e_hat <- rep(mean(D_train), length(test_idx))
    }

    Y_tilde[test_idx] <- Y[test_idx] - m_hat
    D_tilde[test_idx] <- D[test_idx] - e_hat
  }

  # DML estimator
  theta_hat <- sum(D_tilde * Y_tilde) / sum(D_tilde^2)

  # Variance via influence function
  psi <- D_tilde * (Y_tilde - theta_hat * D_tilde)
  J <- mean(D_tilde^2)
  V <- mean(psi^2) / (J^2 * N)
  se <- sqrt(V)

  # Clustered SE at subject level (optional robustness)
  clusters <- avg_df$subj_idx
  unique_clust <- unique(clusters)
  n_clust <- length(unique_clust)
  clust_sums <- tapply(psi, clusters, sum)
  V_clust <- sum(clust_sums^2) / (J^2 * N^2) * (n_clust / (n_clust - 1))
  se_clust <- sqrt(V_clust)

  list(
    theta = theta_hat, se = se, se_clust = se_clust,
    ci_lower = theta_hat - 1.96 * se,
    ci_upper = theta_hat + 1.96 * se,
    ci_lower_clust = theta_hat - 1.96 * se_clust,
    ci_upper_clust = theta_hat + 1.96 * se_clust,
    Y_tilde = Y_tilde, D_tilde = D_tilde,
    learner = learner, K = K
  )
}

# Run DML with each learner
results <- list()

cat("\n  Running DML-LASSO (5-fold)...\n")
results[["DML-LASSO"]] <- run_dml(Y, D, X, K = 5, learner = "lasso")
cat(sprintf("    theta = %.5f (SE = %.5f, SE_clust = %.5f)\n",
            results[["DML-LASSO"]]$theta, results[["DML-LASSO"]]$se,
            results[["DML-LASSO"]]$se_clust))

if (has_rf) {
  cat("  Running DML-RF (5-fold)...\n")
  results[["DML-RF"]] <- run_dml(Y, D, X, K = 5, learner = "rf")
  cat(sprintf("    theta = %.5f (SE = %.5f, SE_clust = %.5f)\n",
              results[["DML-RF"]]$theta, results[["DML-RF"]]$se,
              results[["DML-RF"]]$se_clust))
}

if (has_xgb) {
  cat("  Running DML-XGBoost (5-fold)...\n")
  results[["DML-XGBoost"]] <- run_dml(Y, D, X, K = 5, learner = "xgboost")
  cat(sprintf("    theta = %.5f (SE = %.5f, SE_clust = %.5f)\n",
              results[["DML-XGBoost"]]$theta, results[["DML-XGBoost"]]$se,
              results[["DML-XGBoost"]]$se_clust))
}

# ====================================================================
# 4. SUMMARY TABLE
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("4. PRICE ELASTICITY ESTIMATES: ALL SPECIFICATIONS\n")
cat(strrep("=", 70), "\n")

# Build comparison table
estimate_table <- data.frame(
  Method = c("OLS (no controls)", "OLS + WTP", "OLS + FE",
             "Logit (coefficient)", "Logit (marginal effect)"),
  Estimate = c(theta_ols, theta_ols_wtp, theta_ols_fe, theta_logit, mfx_logit),
  SE = c(se_ols, se_ols_wtp, se_ols_fe, se_logit, NA),
  CI_lower = c(theta_ols - 1.96*se_ols, theta_ols_wtp - 1.96*se_ols_wtp,
               theta_ols_fe - 1.96*se_ols_fe, theta_logit - 1.96*se_logit, NA),
  CI_upper = c(theta_ols + 1.96*se_ols, theta_ols_wtp + 1.96*se_ols_wtp,
               theta_ols_fe + 1.96*se_ols_fe, theta_logit + 1.96*se_logit, NA),
  stringsAsFactors = FALSE
)

for (nm in names(results)) {
  r <- results[[nm]]
  estimate_table <- rbind(estimate_table, data.frame(
    Method = nm,
    Estimate = r$theta,
    SE = r$se_clust,  # use clustered SE
    CI_lower = r$ci_lower_clust,
    CI_upper = r$ci_upper_clust,
    stringsAsFactors = FALSE
  ))
}

cat("\n")
cat(sprintf("  %-25s %10s %10s %22s\n", "Method", "Estimate", "SE", "95% CI"))
cat(strrep("-", 72), "\n")
for (i in 1:nrow(estimate_table)) {
  r <- estimate_table[i, ]
  if (is.na(r$SE)) {
    cat(sprintf("  %-25s %10.5f %10s %22s\n", r$Method, r$Estimate, "--", "--"))
  } else {
    cat(sprintf("  %-25s %10.5f %10.5f  [%8.5f, %8.5f]\n",
                r$Method, r$Estimate, r$SE, r$CI_lower, r$CI_upper))
  }
}
cat(strrep("-", 72), "\n")

# Key diagnostic: are DML estimates stable across learners?
dml_methods <- grep("^DML-", estimate_table$Method)
if (length(dml_methods) >= 2) {
  dml_ests <- estimate_table$Estimate[dml_methods]
  dml_range <- max(dml_ests) - min(dml_ests)
  dml_mean  <- mean(dml_ests)
  cat(sprintf("\n  DML stability: range = %.5f (%.1f%% of mean)\n",
              dml_range, abs(dml_range / dml_mean) * 100))
  if (abs(dml_range / dml_mean) < 0.10) {
    cat("  -> DML estimates STABLE across learners (validates robustness).\n")
    cat("     This parallels B1 finding: ML models agree on prediction ranking.\n")
  } else {
    cat("  -> DML estimates VARY across learners. Nuisance specification matters.\n")
  }
}

# Compare DML to naive
if ("DML-LASSO" %in% names(results)) {
  dml_est <- results[["DML-LASSO"]]$theta
  naive_est <- theta_ols
  bias <- naive_est - dml_est
  cat(sprintf("\n  Bias in naive OLS: %.5f (%.1f%% of DML estimate)\n",
              bias, abs(bias / dml_est) * 100))
  if (abs(dml_est) > abs(naive_est)) {
    cat("  -> DML MORE negative: naive OLS was attenuated (misspecification bias).\n")
    cat("     Confirms that nonlinear g(X) biases the logit price coefficient.\n")
  } else {
    cat("  -> DML LESS negative: naive OLS may have been capturing confounding.\n")
  }
}

# ====================================================================
# 5. FOREST PLOT
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("5. GENERATING FOREST PLOT\n")
cat(strrep("=", 70), "\n")

plot_df <- estimate_table[!is.na(estimate_table$SE), ]
plot_df$Method <- factor(plot_df$Method, levels = rev(plot_df$Method))
plot_df$Type <- ifelse(grepl("DML", plot_df$Method), "DML", "Naive")

pdf(file.path(out_dir, "fig_C2_forest_plot.pdf"), width = 9, height = 5)
ggplot(plot_df, aes(x = Estimate, y = Method, color = Type)) +
  geom_point(size = 3) +
  geom_errorbarh(aes(xmin = CI_lower, xmax = CI_upper), height = 0.2) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_manual(values = c("DML" = "steelblue", "Naive" = "coral")) +
  labs(title = "Causal Price Effect on Purchase: All Specifications",
       subtitle = "DML uses flexible ML for controls; naive methods assume linearity",
       x = "Price Effect (theta: change in P(buy) per $1 price increase)",
       y = "", color = "") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# 6. HETEROGENEOUS EFFECTS (GATE analysis)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("6. GROUP AVERAGE TREATMENT EFFECTS (GATE)\n")
cat(strrep("=", 70), "\n")

# Use the best DML learner's residuals
focal_dml <- if ("DML-RF" %in% names(results)) "DML-RF" else "DML-LASSO"
res <- results[[focal_dml]]

# Add residuals back to data
avg_df$Y_tilde <- res$Y_tilde
avg_df$D_tilde <- res$D_tilde

# GATE by surplus bin
gate_surplus <- avg_df %>%
  group_by(surplus_bin) %>%
  summarise(
    theta = sum(D_tilde * Y_tilde) / sum(D_tilde^2),
    n = n(),
    .groups = "drop"
  )
# SE via influence function within each group
gate_surplus$se <- NA
for (i in 1:nrow(gate_surplus)) {
  bin <- gate_surplus$surplus_bin[i]
  mask <- avg_df$surplus_bin == bin
  Dt <- avg_df$D_tilde[mask]
  Yt <- avg_df$Y_tilde[mask]
  th <- gate_surplus$theta[i]
  psi <- Dt * (Yt - th * Dt)
  J <- mean(Dt^2)
  n_g <- sum(mask)
  gate_surplus$se[i] <- sqrt(mean(psi^2) / (J^2 * n_g))
}

cat("\n  GATE by Surplus Bin:\n")
cat(sprintf("  %-12s %10s %8s %22s %6s\n", "Bin", "theta", "SE", "95% CI", "N"))
cat(strrep("-", 65), "\n")
for (i in 1:nrow(gate_surplus)) {
  r <- gate_surplus[i, ]
  cat(sprintf("  %-12s %10.5f %8.5f  [%8.5f, %8.5f] %6d\n",
              r$surplus_bin, r$theta, r$se,
              r$theta - 1.96*r$se, r$theta + 1.96*r$se, r$n))
}

# GATE by consistency tercile
gate_consist <- avg_df %>%
  group_by(consistency_tercile) %>%
  summarise(
    theta = sum(D_tilde * Y_tilde) / sum(D_tilde^2),
    n = n(),
    .groups = "drop"
  )
gate_consist$se <- NA
for (i in 1:nrow(gate_consist)) {
  terc <- gate_consist$consistency_tercile[i]
  mask <- avg_df$consistency_tercile == terc
  Dt <- avg_df$D_tilde[mask]
  Yt <- avg_df$Y_tilde[mask]
  th <- gate_consist$theta[i]
  psi <- Dt * (Yt - th * Dt)
  J <- mean(Dt^2)
  n_g <- sum(mask)
  gate_consist$se[i] <- sqrt(mean(psi^2) / (J^2 * n_g))
}

cat("\n  GATE by Consumer Consistency:\n")
cat(sprintf("  %-20s %10s %8s %22s %6s\n", "Tercile", "theta", "SE", "95% CI", "N"))
cat(strrep("-", 72), "\n")
for (i in 1:nrow(gate_consist)) {
  r <- gate_consist[i, ]
  cat(sprintf("  %-20s %10.5f %8.5f  [%8.5f, %8.5f] %6d\n",
              r$consistency_tercile, r$theta, r$se,
              r$theta - 1.96*r$se, r$theta + 1.96*r$se, r$n))
}

# GATE by difficulty group
avg_df$close_call   <- as.integer(avg_df$surplus_bin == "Close-call")
avg_df$inconsistent <- as.integer(avg_df$consistency_tercile == "Low-consistency")
avg_df$difficulty <- ifelse(
  avg_df$close_call == 1 & avg_df$inconsistent == 1, "Hard",
  ifelse(avg_df$close_call == 1 & avg_df$inconsistent == 0, "Medium-Hard",
  ifelse(avg_df$close_call == 0 & avg_df$inconsistent == 1, "Medium-Easy",
         "Easy")))

gate_diff <- avg_df %>%
  group_by(difficulty) %>%
  summarise(
    theta = sum(D_tilde * Y_tilde) / sum(D_tilde^2),
    n = n(),
    .groups = "drop"
  )
gate_diff$se <- NA
for (i in 1:nrow(gate_diff)) {
  d <- gate_diff$difficulty[i]
  mask <- avg_df$difficulty == d
  Dt <- avg_df$D_tilde[mask]
  Yt <- avg_df$Y_tilde[mask]
  th <- gate_diff$theta[i]
  psi <- Dt * (Yt - th * Dt)
  J <- mean(Dt^2)
  n_g <- sum(mask)
  gate_diff$se[i] <- sqrt(mean(psi^2) / (J^2 * n_g))
}

cat("\n  GATE by Difficulty Group:\n")
for (i in 1:nrow(gate_diff)) {
  r <- gate_diff[i, ]
  cat(sprintf("    %-12s: theta=%.5f (SE=%.5f), N=%d\n",
              r$difficulty, r$theta, r$se, r$n))
}

# --- Figure 2: GATE by surplus bin ---
gate_surplus$surplus_bin <- factor(gate_surplus$surplus_bin,
  levels = c("Close-call", "Moderate", "Clear", "Obvious"))

pdf(file.path(out_dir, "fig_C2_gate_surplus_bin.pdf"), width = 8, height = 5)
ggplot(gate_surplus, aes(x = surplus_bin, y = theta)) +
  geom_point(size = 3, color = "steelblue") +
  geom_errorbar(aes(ymin = theta - 1.96*se, ymax = theta + 1.96*se),
                width = 0.2, color = "steelblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = res$theta, linetype = "dotted", color = "red") +
  annotate("text", x = 0.5, y = res$theta,
           label = sprintf("Overall: %.4f", res$theta),
           hjust = 0, vjust = -0.5, color = "red", size = 3.5) +
  labs(title = "Heterogeneous Price Effects by Decision Difficulty",
       subtitle = "Group Average Treatment Effects (GATE) from DML",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Price Effect (theta)") +
  theme_minimal(base_size = 12)
dev.off()

# --- Figure 3: GATE by difficulty staircase ---
gate_diff$difficulty <- factor(gate_diff$difficulty,
  levels = c("Easy", "Medium-Easy", "Medium-Hard", "Hard"))

pdf(file.path(out_dir, "fig_C2_gate_difficulty.pdf"), width = 8, height = 5)
ggplot(gate_diff, aes(x = difficulty, y = theta)) +
  geom_point(size = 3, color = "steelblue") +
  geom_errorbar(aes(ymin = theta - 1.96*se, ymax = theta + 1.96*se),
                width = 0.2, color = "steelblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(title = "Causal Price Effect Across the Difficulty Staircase",
       subtitle = "Does price sensitivity vary with estimation difficulty?",
       x = "Estimation Difficulty (from Extension 6)",
       y = "Price Effect (theta)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# 7. ROBUSTNESS: SENSITIVITY TO NUMBER OF FOLDS
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("7. ROBUSTNESS: SENSITIVITY TO NUMBER OF FOLDS\n")
cat(strrep("=", 70), "\n")

fold_sensitivity <- data.frame(
  K = integer(), Learner = character(),
  theta = numeric(), se = numeric(),
  stringsAsFactors = FALSE
)

for (K in c(3, 5, 10)) {
  cat(sprintf("  K=%d folds:\n", K))
  for (learner_name in c("lasso", if (has_rf) "rf", if (has_xgb) "xgboost")) {
    r <- tryCatch(
      run_dml(Y, D, X, K = K, learner = learner_name, seed = 42),
      error = function(e) NULL
    )
    if (!is.null(r)) {
      cat(sprintf("    %-10s: theta=%.5f (SE=%.5f)\n",
                  learner_name, r$theta, r$se_clust))
      fold_sensitivity <- rbind(fold_sensitivity, data.frame(
        K = K, Learner = toupper(learner_name),
        theta = r$theta, se = r$se_clust
      ))
    }
  }
}

cat("\n  Fold Sensitivity Summary:\n")
print(fold_sensitivity)

# --- Figure 4: Robustness to folds ---
if (nrow(fold_sensitivity) > 2) {
  fold_sensitivity$K <- factor(fold_sensitivity$K)
  pdf(file.path(out_dir, "fig_C2_fold_sensitivity.pdf"), width = 8, height = 5)
  print(ggplot(fold_sensitivity, aes(x = K, y = theta, color = Learner, group = Learner)) +
    geom_point(size = 3, position = position_dodge(0.3)) +
    geom_errorbar(aes(ymin = theta - 1.96*se, ymax = theta + 1.96*se),
                  width = 0.2, position = position_dodge(0.3)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    scale_color_brewer(palette = "Set1") +
    labs(title = "DML Robustness: Sensitivity to Number of Folds",
         subtitle = "Stable estimates → robust to cross-fitting specification",
         x = "Number of Cross-Fitting Folds (K)",
         y = "Price Effect (theta)",
         color = "Nuisance Learner") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top"))
  dev.off()
}

# ====================================================================
# 8. STACKED DML (weighted ensemble of learners)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("8. STACKED DML\n")
cat(strrep("=", 70), "\n")

# Simple average of DML estimates across learners
dml_estimates <- sapply(results, function(r) r$theta)
dml_ses       <- sapply(results, function(r) r$se_clust)

# Inverse-variance weighted average
weights <- 1 / dml_ses^2
weights <- weights / sum(weights)
theta_stacked <- sum(weights * dml_estimates)
se_stacked    <- sqrt(1 / sum(1 / dml_ses^2))

cat(sprintf("  Stacked DML (inverse-variance weighted):\n"))
cat(sprintf("    theta = %.5f (SE = %.5f)\n", theta_stacked, se_stacked))
cat(sprintf("    95%% CI: [%.5f, %.5f]\n",
            theta_stacked - 1.96*se_stacked, theta_stacked + 1.96*se_stacked))

# Add to table
estimate_table <- rbind(estimate_table, data.frame(
  Method = "DML-Stacked",
  Estimate = theta_stacked,
  SE = se_stacked,
  CI_lower = theta_stacked - 1.96*se_stacked,
  CI_upper = theta_stacked + 1.96*se_stacked,
  stringsAsFactors = FALSE
))

# ====================================================================
# 9. SAVE ALL OUTPUTS
# ====================================================================

write.csv(estimate_table, file.path(out_dir, "table_elasticity_estimates.csv"),
          row.names = FALSE)
write.csv(gate_surplus, file.path(out_dir, "table_gate_surplus_bin.csv"),
          row.names = FALSE)
write.csv(gate_consist, file.path(out_dir, "table_gate_consistency.csv"),
          row.names = FALSE)
write.csv(gate_diff, file.path(out_dir, "table_gate_difficulty.csv"),
          row.names = FALSE)
write.csv(fold_sensitivity, file.path(out_dir, "table_fold_sensitivity.csv"),
          row.names = FALSE)

sink(file.path(out_dir, "full_output.txt"))
cat("=== EXTENSION C2: DOUBLE/DEBIASED ML ===\n\n")
cat("Price Elasticity Estimates:\n")
print(estimate_table, digits = 5)
cat("\nGATE by Surplus Bin:\n")
print(gate_surplus, digits = 5)
cat("\nGATE by Consistency:\n")
print(gate_consist, digits = 5)
cat("\nGATE by Difficulty:\n")
print(gate_diff, digits = 5)
cat("\nFold Sensitivity:\n")
print(fold_sensitivity, digits = 5)
cat(sprintf("\nStacked DML: theta=%.5f (SE=%.5f)\n", theta_stacked, se_stacked))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension C2 Complete ===\n")
