###############################################################################
# run_figures.R — Generate Figures 2, 3, 4/5, 7
# Runs AFTER combine_results.R has produced the final CSVs.
###############################################################################

REPLICATION_DIR <- path.expand("~/Econometric II/AEJ_revision_221003")
OUTPUT_DIR  <- file.path(REPLICATION_DIR, "output")
FIGURES_DIR <- file.path(REPLICATION_DIR, "codes", "figures")
setwd(file.path(REPLICATION_DIR, "data", "combined"))

cat("=== Generating Figures 2, 3, 4/5, 7 ===\n")
cat("Started:", format(Sys.time()), "\n\n")

suppressPackageStartupMessages({
  library(dplyr); library(reshape2); library(ggplot2); library(plotrix)
})

fix_and_source <- function(script_path, label) {
  cat(label, "...\n")
  code <- readLines(script_path, warn = FALSE)
  code <- gsub('"/Users/JAE JOON LEE/Documents/([^"]+)"',
               paste0('"', OUTPUT_DIR, '/\\1"'), code)
  code <- gsub('"C:/Users/JAE JOON LEE/Documents/([^"]+)"',
               paste0('"', OUTPUT_DIR, '/\\1"'), code)
  tmp <- tempfile(fileext = ".R"); writeLines(code, tmp)
  tryCatch(source(tmp, local = FALSE, echo = FALSE),
           error = function(e) cat("  ERROR:", conditionMessage(e), "\n"))
  file.remove(tmp)
  cat("  Done.\n")
}

# ---- Figure 2: WTP Distributions ----
fix_and_source(file.path(FIGURES_DIR, "Figure_2.R"), "Figure 2")

# ---- Figure 3: Purchase Frequency (pure R, no MATLAB) ----
cat("Figure 3 ...\n")
fig3_code <- readLines(file.path(FIGURES_DIR, "Figure_3_C2.R"), warn = FALSE)
matlab_start <- grep("create a MATLAB script", fig3_code, ignore.case = TRUE)[1]
if (!is.na(matlab_start)) fig3_code <- fig3_code[1:(matlab_start - 1)]
tmp <- tempfile(fileext = ".R"); writeLines(fig3_code, tmp)
source(tmp, local = FALSE, echo = FALSE); file.remove(tmp)

fig3_data <- read.csv("summary_fig3.csv")
colnames(fig3_data) <- c("X", "surplus", "buy_rate")
fit <- nls(buy_rate ~ L / (1 + exp(-k * (surplus - x0))),
           data = fig3_data,
           start = list(L = 1, k = 2, x0 = 0),
           control = nls.control(maxiter = 500))

x_seq <- seq(-4, 4, by = 0.01)
y_pred <- coef(fit)["L"] / (1 + exp(-coef(fit)["k"] * (x_seq - coef(fit)["x0"])))

pdf(file = file.path(OUTPUT_DIR, "Figure_3.pdf"), width = 6, height = 5)
plot(fig3_data$surplus, fig3_data$buy_rate, pch = 1, col = "gray40", cex = 1.2,
     xlab = "WTP - Price", ylab = "%% of Purchase",
     xlim = c(-4, 4), ylim = c(0, 1), main = "")
lines(x_seq, y_pred, col = "red", lwd = 2)
segments(-4, 0, 0, 0, col = "blue", lwd = 2, lty = 2)
segments(0, 1, 4, 1, col = "blue", lwd = 2, lty = 2)
legend("bottomright",
       legend = c("Actual Responses", "Best Fit Logistic Function", "BDM Prediction"),
       pch = c(1, NA, NA), lty = c(NA, 1, 2),
       col = c("gray40", "red", "blue"), lwd = c(NA, 2, 2))
dev.off()
cat("  Done.\n")

# ---- Figures 4 & 5: Learning Curves ----
fix_and_source(file.path(FIGURES_DIR, "Figure_4_5_C4_C5_C6_C7.R"), "Figures 4 & 5")

# ---- Figure 7: Heatmap ----
fix_and_source(file.path(FIGURES_DIR, "Figure_7.R"), "Figure 7")

cat("\nAll figures complete at", format(Sys.time()), "\n")
