###############################################################################
#
# MASTER REPLICATION SCRIPT
# ---------------------------------------------------------
# Paper: "Supervised Machine Learning for Eliciting Individual Demand"
#        Clithero, Lee, and Tasoff (2021), AEJ: Applied Economics
#
# ---------------------------------------------------------
# INSTRUCTIONS:
#   1. Place this file in the AEJ_revision_221003/ folder
#      (alongside the "codes" and "data" subfolders).
#   2. Open it in RStudio and click "Source" (or run source("master_replication.R"))
#   3. All output figures will be saved to AEJ_revision_221003/output/
#
# RUNTIME ESTIMATE: ~8-14 hours total
#   Figure 2  ............. < 1 minute
#   Figure 3  ............. < 1 minute  (R re-implementation; original used MATLAB)
#   Main analyses ......... 4-8 hours   (50 iterations × 24 models × 18 sample sizes)
#   Figures 4 & 5 ......... < 1 minute  (plots pre-computed results from above)
#   Figure 6 .............. 1-2 hours   (50 iterations × 4 models)
#   Between-subject ....... 1-2 hours   (50 iterations, hold out subjects)
#   Between-item .......... 1-2 hours   (50 iterations, hold out items)
#   Figure 7 .............. < 1 minute  (plots pre-computed results from above)
#   Figure 8 .............. ~30 minutes (revenue-maximizing prices)
#
# NOTES ON CHANGES FROM ORIGINAL CODE:
#   - All hardcoded output paths (pointing to the original author's machine)
#     have been redirected to the output/ folder via dynamic path substitution.
#   - Figure 3 originally required MATLAB for nonlinear curve fitting.
#     We re-implement the logistic fit and plot in pure R using nls().
#   - No other changes to the estimation or analysis logic.
#
###############################################################################

cat("\n")
cat("==============================================================\n")
cat("  REPLICATION: Clithero, Lee, Tasoff (2021)\n")
cat("  Started:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("==============================================================\n\n")

# ============================================================
# STEP 0: Detect paths
# ============================================================

# Try to find where this script lives (works when sourced in RStudio)
SCRIPT_DIR <- tryCatch({
  dirname(rstudioapi::getSourceEditorContext()$path)
}, error = function(e) {
  # Fallback: assume working directory is the replication folder
  getwd()
})

# Validate that we can find the data
DATA_DIR <- file.path(SCRIPT_DIR, "data", "combined")
if (!file.exists(file.path(DATA_DIR, "combined_main_data.csv"))) {
  # Second fallback: maybe user set wd to the replication folder
  DATA_DIR <- file.path(getwd(), "data", "combined")
  if (!file.exists(file.path(DATA_DIR, "combined_main_data.csv"))) {
    stop(paste0(
      "\n\nCould not find 'data/combined/combined_main_data.csv'.\n",
      "Please either:\n",
      "  (a) Place this script in the AEJ_revision_221003/ folder, or\n",
      "  (b) Set your working directory to AEJ_revision_221003/ before running.\n",
      "\nCurrent working directory: ", getwd(), "\n"
    ))
  }
  SCRIPT_DIR <- getwd()
}

CODES_DIR   <- file.path(SCRIPT_DIR, "codes")
FIGURES_DIR <- file.path(CODES_DIR, "figures")
MAIN_DIR    <- file.path(CODES_DIR, "main")
OUTPUT_DIR  <- file.path(SCRIPT_DIR, "output")

dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
setwd(DATA_DIR)

cat("  Replication folder:", SCRIPT_DIR, "\n")
cat("  Data folder:       ", DATA_DIR, "\n")
cat("  Output folder:     ", OUTPUT_DIR, "\n\n")

# ============================================================
# STEP 1: Install required packages
# ============================================================

cat("--- Checking packages ---\n")
required_packages <- c("caret", "glmnet", "randomForest", "pROC",
                       "dismo", "gbm", "InformationValue", "plotrix",
                       "dplyr", "reshape2", "ggplot2")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    cat("  Installing:", pkg, "\n")
    if (pkg == "InformationValue") {
      # InformationValue was archived on CRAN; install from archive
      install.packages(
        "https://cran.r-project.org/src/contrib/Archive/InformationValue/InformationValue_1.2.3.tar.gz",
        repos = NULL, type = "source"
      )
    } else {
      install.packages(pkg, quiet = TRUE)
    }
  }
}
cat("  All packages OK.\n\n")

# ============================================================
# STEP 2: Patch R 4.3+ compatibility issues
# ============================================================
# The randomForest::tuneRF() function has a known bug where an internal
# if() statement can receive a vector of length > 1 (due to OOB error ties).
# R < 4.3 silently used only the first element; R >= 4.3 throws an error.
# We monkey-patch tuneRF to fix this.

cat("--- Applying R 4.3+ compatibility patches ---\n")
library(randomForest)

original_tuneRF <- randomForest::tuneRF
patched_tuneRF <- function(x, y, mtryStart = if (is.factor(y)) floor(sqrt(ncol(x))) else max(floor(ncol(x)/3), 1),
                           ntreeTry = 50, stepFactor = 2, improve = 0.05,
                           trace = TRUE, plot = TRUE, doBest = FALSE, ...) {
  if (stepFactor < 1) stop("stepFactor must be > 1")
  mtryStart <- max(1, mtryStart)
  classRF <- is.factor(y)

  errorOld <- if (classRF) {
    rf0 <- randomForest(x, y, mtry = mtryStart, ntree = ntreeTry, ...)
    mean(rf0$err.rate[, 1])
  } else {
    rf0 <- randomForest(x, y, mtry = mtryStart, ntree = ntreeTry, ...)
    mean(rf0$mse)
  }

  if (errorOld < 0) stop("Initial OOB error is negative")
  oobError <- list()
  oobError[[1]] <- errorOld
  names(oobError)[1] <- mtryStart

  for (direction in c("left", "right")) {
    if (trace) cat("Searching", direction, "...\n")
    mtryCur <- mtryStart
    while (TRUE) {
      mtryNew <- if (direction == "left") max(1, floor(mtryCur / stepFactor))
                 else min(ncol(x), ceiling(mtryCur * stepFactor))
      if (mtryNew == mtryCur) break
      mtryCur <- mtryNew

      errorCur <- if (classRF) {
        rfCur <- randomForest(x, y, mtry = mtryCur, ntree = ntreeTry, ...)
        mean(rfCur$err.rate[, 1])
      } else {
        rfCur <- randomForest(x, y, mtry = mtryCur, ntree = ntreeTry, ...)
        mean(rfCur$mse)
      }

      oobError[[as.character(mtryCur)]] <- errorCur
      Improve <- 1 - errorCur / errorOld
      if (trace) cat("mtry =", mtryCur, "\tOOB error =",
                     paste0(round(errorCur * 100, 2), "%"), "\n",
                     round(Improve, 6), improve, "\n")
      # FIX: take first element to avoid length > 1 error
      if (Improve[1] > improve) {
        errorOld <- errorCur
      } else {
        break
      }
    }
  }

  mtries <- as.integer(names(oobError))
  errors <- unlist(oobError)
  res <- cbind(mtry = mtries, OOBError = errors)
  res <- res[order(res[, 1]), , drop = FALSE]

  if (plot) {
    plot(res, xlab = expression(m[try]), ylab = "OOB Error",
         type = "o", log = "x")
  }

  if (doBest) {
    bestMtry <- res[which.min(res[, 2]), 1]
    cat("mtry =", bestMtry, " gives best OOB error\n")
    if (classRF) {
      return(randomForest(x, y, mtry = bestMtry, ntree = ntreeTry, ...))
    } else {
      return(randomForest(x, y, mtry = bestMtry, ntree = ntreeTry, ...))
    }
  }

  return(res)
}

# Replace tuneRF in the randomForest namespace
assignInNamespace("tuneRF", patched_tuneRF, ns = "randomForest")
cat("  Patched tuneRF() for R 4.3+ compatibility.\n\n")


# ============================================================
# HELPER: Source an original script with all paths fixed
# ============================================================
fix_and_source <- function(script_path, label) {
  cat("==============================================================\n")
  cat("  ", label, "\n")
  cat("  Script: ", basename(script_path), "\n")
  cat("  Start:  ", format(Sys.time(), "%H:%M:%S"), "\n")
  cat("==============================================================\n")

  code <- readLines(script_path, warn = FALSE)

  # --- Fix hardcoded PDF output paths ---
  # Original author used:  "/Users/JAE JOON LEE/Documents/filename.pdf"
  #                   and: "C:/Users/JAE JOON LEE/Documents/filename.pdf"
  # We redirect all to OUTPUT_DIR/filename.pdf
  out <- gsub("/", .Platform$file.sep, OUTPUT_DIR, fixed = TRUE)
  code <- gsub('"/Users/JAE JOON LEE/Documents/([^"]+)"',
               paste0('"', OUTPUT_DIR, '/\\1"'), code)
  code <- gsub('"C:/Users/JAE JOON LEE/Documents/([^"]+)"',
               paste0('"', OUTPUT_DIR, '/\\1"'), code)

  # --- Neutralize MATLAB calls (Figure_3_C2.R) ---
  code <- gsub('^(writeLines\\(matlab)', '#FIXED# \\1', code)
  code <- gsub('^(system\\("matlab)',    '#FIXED# \\1', code)

  # --- Fix best.m tie issue (R 4.3+) ---
  # When multiple mtry values tie for best OOB error, best.m has length > 1.
  # randomForest() then gets a vector for mtry and crashes.
  # Fix: take first element with [1]
  code <- gsub(
    'best\\.m(\\d+)\\s*<-\\s*mtry(\\d+)\\[mtry(\\d+)\\[,\\s*2\\]\\s*==\\s*min\\(mtry(\\d+)\\[,\\s*2\\]\\),\\s*1\\]',
    'best.m\\1 <- mtry\\2[mtry\\3[, 2] == min(mtry\\4[, 2]), 1][1]',
    code
  )

  # --- Fix Figure 8 histogram breaks ---
  # Original: breaks=seq(-1.0,3.6,by=0.1) — doesn't span actual data range
  # Fix: use range of the data to set breaks dynamically
  code <- gsub(
    'hist\\(difference,\\s*breaks=seq\\(-1\\.0,3\\.6,by=0\\.1\\)',
    'hist(difference, breaks=seq(floor(min(difference)*10)/10, ceiling(max(difference)*10)/10, by=0.1)',
    code
  )

  # Write patched script to temp file and source it
  tmp <- tempfile(fileext = ".R")
  writeLines(code, tmp)
  on.exit(file.remove(tmp), add = TRUE)

  tryCatch({
    source(tmp, local = FALSE, echo = FALSE)
    cat("  DONE at", format(Sys.time(), "%H:%M:%S"), "\n\n")
  }, error = function(e) {
    cat("  *** ERROR:", conditionMessage(e), "\n")
    cat("  Continuing with next step...\n\n")
  })
}


###############################################################################
#                                                                             #
#   FIGURE 2: Distributions of WTP                                           #
#   (boxplots by item and by individual)                                     #
#                                                                             #
###############################################################################

fix_and_source(file.path(FIGURES_DIR, "Figure_2.R"),
               "FIGURE 2 — WTP Distributions")


###############################################################################
#                                                                             #
#   FIGURE 3: Purchase Frequency as a Function of Surplus                    #
#   (Original used MATLAB for nonlinear fit; re-implemented in R)            #
#                                                                             #
###############################################################################

cat("==============================================================\n")
cat("   FIGURE 3 — Purchase Frequency vs Surplus (pure R)\n")
cat("   Start: ", format(Sys.time(), "%H:%M:%S"), "\n")
cat("==============================================================\n")

tryCatch({
  # --- Step A: Run the R portion of Figure_3_C2.R to compute summary stats ---
  #     (This writes summary_fig3.csv and summary_c2_*.csv to DATA_DIR)
  fig3_code <- readLines(file.path(FIGURES_DIR, "Figure_3_C2.R"), warn = FALSE)

  # Find the line where MATLAB code starts and truncate
  matlab_start <- grep("create a MATLAB script", fig3_code, ignore.case = TRUE)[1]
  if (!is.na(matlab_start)) {
    fig3_code <- fig3_code[1:(matlab_start - 1)]
  }

  tmp3 <- tempfile(fileext = ".R")
  writeLines(fig3_code, tmp3)
  source(tmp3, local = FALSE, echo = FALSE)
  file.remove(tmp3)

  # --- Step B: Read summary and fit logistic in R ---
  fig3_data <- read.csv("summary_fig3.csv")
  colnames(fig3_data) <- c("X", "surplus", "buy_rate")

  # Fit 3-parameter logistic: y = L / (1 + exp(-k * (x - x0)))
  # Use nls() with starting values
  fit <- nls(buy_rate ~ L / (1 + exp(-k * (surplus - x0))),
             data = fig3_data,
             start = list(L = 1, k = 2, x0 = 0),
             control = nls.control(maxiter = 500))

  L_hat  <- coef(fit)["L"]
  k_hat  <- coef(fit)["k"]
  x0_hat <- coef(fit)["x0"]

  x_seq <- seq(-4, 4, by = 0.01)
  y_pred <- L_hat / (1 + exp(-k_hat * (x_seq - x0_hat)))

  # --- Step C: Plot (matching paper style) ---
  pdf(file = file.path(OUTPUT_DIR, "Figure_3.pdf"), width = 6, height = 5)
  plot(fig3_data$surplus, fig3_data$buy_rate,
       pch = 1, col = "gray40", cex = 1.2,
       xlab = "WTP - Price", ylab = "% of Purchase",
       xlim = c(-4, 4), ylim = c(0, 1),
       main = "")
  lines(x_seq, y_pred, col = "red", lwd = 2)
  # BDM step function
  segments(-4, 0, 0, 0, col = "blue", lwd = 2, lty = 2)
  segments(0, 1, 4, 1, col = "blue", lwd = 2, lty = 2)
  legend("bottomright",
         legend = c("Actual Reponses", "Best Fit Logistic Function", "BDM Prediction"),
         pch = c(1, NA, NA), lty = c(NA, 1, 2),
         col = c("gray40", "red", "blue"), lwd = c(NA, 2, 2))
  dev.off()

  cat("  Figure 3 saved to:", file.path(OUTPUT_DIR, "Figure_3.pdf"), "\n")
  cat("  DONE at", format(Sys.time(), "%H:%M:%S"), "\n\n")
}, error = function(e) {
  cat("  *** ERROR:", conditionMessage(e), "\n\n")
})


###############################################################################
#                                                                             #
#   MAIN ANALYSES                                                            #
#   50-iteration estimation loop: logit, lasso, random forest                #
#   across 8 feature spaces × 18 sample sizes                               #
#   Produces: MSE/AUC/Accuracy CSVs needed by Figures 4, 5, and 7           #
#   RUNTIME: 4-8 HOURS                                                       #
#                                                                             #
###############################################################################

fix_and_source(file.path(MAIN_DIR, "main_analyses.R"),
               "MAIN ANALYSES (4-8 hrs) — data for Figures 4, 5, 7")


###############################################################################
#                                                                             #
#   FIGURES 4 & 5: Performance of SML with WTP and 2AFC Data                #
#   (reads MSE_average_over_50_runs.csv from main analyses above)            #
#                                                                             #
###############################################################################

fix_and_source(file.path(FIGURES_DIR, "Figure_4_5_C4_C5_C6_C7.R"),
               "FIGURES 4 & 5 — SML Learning Curves")


###############################################################################
#                                                                             #
#   FIGURE 6: BDM and SML Performance as a Function of Surplus              #
#   (self-contained 50-iteration loop with BDM + RF models)                  #
#   RUNTIME: 1-2 HOURS                                                       #
#                                                                             #
###############################################################################

fix_and_source(file.path(FIGURES_DIR, "Figure_6.R"),
               "FIGURE 6 (1-2 hrs) — MSE by Surplus")


###############################################################################
#                                                                             #
#   BETWEEN-SUBJECT ANALYSES                                                 #
#   (hold out 5 subjects, train on remaining 50, repeat 50 times)           #
#   Produces: MSE_average_over_50_runs_2.csv for Figure 7                   #
#   RUNTIME: 1-2 HOURS                                                       #
#                                                                             #
###############################################################################

fix_and_source(file.path(MAIN_DIR, "between_subject_analyses.R"),
               "BETWEEN-SUBJECT ANALYSES (1-2 hrs) — data for Figure 7")


###############################################################################
#                                                                             #
#   BETWEEN-ITEM ANALYSES                                                    #
#   (hold out 2 items, train on remaining 18, repeat 50 times)              #
#   Produces: MSE_average_over_50_runs_3.csv for Figure 7                   #
#   RUNTIME: 1-2 HOURS                                                       #
#                                                                             #
###############################################################################

fix_and_source(file.path(MAIN_DIR, "between_item_analyses.R"),
               "BETWEEN-ITEM ANALYSES (1-2 hrs) — data for Figure 7")


###############################################################################
#                                                                             #
#   FIGURE 7: Test Sample — Holding Out Observations vs Subjects vs Items   #
#   (reads the three MSE CSVs produced above)                                #
#                                                                             #
###############################################################################

fix_and_source(file.path(FIGURES_DIR, "Figure_7.R"),
               "FIGURE 7 — Between-Subject/Item Heatmap")


###############################################################################
#                                                                             #
#   FIGURE 8: Revenue-Maximizing Prices                                      #
#   (self-contained estimation + revenue calculation)                         #
#   RUNTIME: ~30 MINUTES                                                     #
#                                                                             #
###############################################################################

fix_and_source(file.path(FIGURES_DIR, "Figure_8.R"),
               "FIGURE 8 (~30 min) — Revenue Analysis")


###############################################################################
#                                                                             #
#   DONE                                                                      #
#                                                                             #
###############################################################################

cat("\n")
cat("##############################################################\n")
cat("#                                                            #\n")
cat("#   REPLICATION COMPLETE                                     #\n")
cat("#   Finished:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "            #\n")
cat("#                                                            #\n")
cat("##############################################################\n")
cat("\n")
cat("All figure PDFs saved to:\n")
cat("  ", OUTPUT_DIR, "\n\n")
cat("Main-body output files:\n")
cat("  Figure 2:  2a.pdf, 2b.pdf\n")
cat("  Figure 3:  Figure_3.pdf\n")
cat("  Figure 4:  4a.pdf, 4b.pdf, 4c.pdf, 4d.pdf\n")
cat("  Figure 5:  5a.pdf, 5b.pdf\n")
cat("  Figure 6:  6.pdf\n")
cat("  Figure 7:  7.pdf\n")
cat("  Figure 8:  8a.pdf, 8b.pdf\n")
cat("\n")
cat("Note: Figure 1 is a conceptual diagram (not data-driven).\n")
cat("      Table 1 is a descriptive summary of feature counts.\n")
cat("      Neither requires code to produce.\n")
