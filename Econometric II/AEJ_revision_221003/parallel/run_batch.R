###############################################################################
# run_batch.R — Run a subset of iterations from any analysis script
#
# USAGE (called by SLURM array jobs):
#   Rscript run_batch.R <script_path> <iter_start> <iter_end> <task_id>
#
# STRATEGY:
#   1. Source the setup portion of the script (before the for loop)
#   2. Apply R 4.3+ compatibility patches
#   3. Run only the assigned iterations (iter_start:iter_end)
#   4. Save all result matrices to partial_<script>_<task_id>.rds
#
# Since unrun iterations remain as zeros in the pre-allocated matrices,
# the combine step simply adds all partial matrices together.
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 4) stop("Usage: Rscript run_batch.R <script> <start> <end> <task_id>")

SCRIPT_PATH <- args[1]
ITER_START  <- as.integer(args[2])
ITER_END    <- as.integer(args[3])
TASK_ID     <- args[4]

SCRIPT_NAME <- tools::file_path_sans_ext(basename(SCRIPT_PATH))

cat("==============================================================\n")
cat("  PARALLEL BATCH: ", SCRIPT_NAME, "\n")
cat("  Iterations:     ", ITER_START, "to", ITER_END, "\n")
cat("  Task ID:        ", TASK_ID, "\n")
cat("  Started:        ", format(Sys.time()), "\n")
cat("==============================================================\n\n")

# --- Setup paths ---
REPLICATION_DIR <- path.expand("~/Econometric II/AEJ_revision_221003")
DATA_DIR   <- file.path(REPLICATION_DIR, "data", "combined")
OUTPUT_DIR <- file.path(REPLICATION_DIR, "output")
PARTIAL_DIR <- file.path(REPLICATION_DIR, "parallel_partials")

dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(PARTIAL_DIR, showWarnings = FALSE, recursive = TRUE)
setwd(DATA_DIR)

cat("  Working dir:", getwd(), "\n\n")

# --- Load packages ---
cat("--- Loading packages ---\n")
suppressPackageStartupMessages({
  library(caret)
  library(glmnet)
  library(randomForest)
  library(pROC)
  library(dismo)
  library(gbm)
  library(InformationValue)
  library(plotrix)
  library(dplyr)
  library(reshape2)
  library(ggplot2)
})

# --- Patch tuneRF for R 4.3+ ---
cat("--- Applying R 4.3+ patches ---\n")
patched_tuneRF <- function(x, y,
    mtryStart = if (is.factor(y)) floor(sqrt(ncol(x))) else max(floor(ncol(x)/3), 1),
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

  oobError <- list()
  oobError[[as.character(mtryStart)]] <- errorOld
  if (trace) cat("mtry =", mtryStart, " OOB error =",
                 paste0(round(errorOld * 100, 2), "%"), "\n")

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
                     round(Improve[1], 6), improve, "\n")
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
  if (plot) tryCatch(
    plot(res, xlab = expression(m[try]), ylab = "OOB Error", type = "o", log = "x"),
    error = function(e) NULL
  )
  if (doBest) {
    bestMtry <- res[which.min(res[, 2]), 1]
    return(randomForest(x, y, mtry = bestMtry, ntree = ntreeTry, ...))
  }
  return(res)
}
assignInNamespace("tuneRF", patched_tuneRF, ns = "randomForest")
cat("  tuneRF patched.\n\n")

# =====================================================================
# Read and modify the original script
# =====================================================================
code <- readLines(SCRIPT_PATH, warn = FALSE)

# --- Apply path fixes ---
code <- gsub('"/Users/JAE JOON LEE/Documents/([^"]+)"',
             paste0('"', OUTPUT_DIR, '/\\1"'), code)
code <- gsub('"C:/Users/JAE JOON LEE/Documents/([^"]+)"',
             paste0('"', OUTPUT_DIR, '/\\1"'), code)

# --- Neutralize MATLAB calls ---
code <- gsub('^(writeLines\\(matlab)', '#FIXED# \\1', code)
code <- gsub('^(system\\("matlab)',    '#FIXED# \\1', code)

# --- Fix best.m ties ---
code <- gsub(
  'best\\.m(\\d+)\\s*<-\\s*mtry(\\d+)\\[mtry(\\d+)\\[,\\s*2\\]\\s*==\\s*min\\(mtry(\\d+)\\[,\\s*2\\]\\),\\s*1\\]',
  'best.m\\1 <- mtry\\2[mtry\\3[, 2] == min(mtry\\4[, 2]), 1][1]',
  code
)

# --- Fix Figure 8 histogram breaks ---
code <- gsub(
  'hist\\(difference,\\s*breaks=seq\\(-1\\.0,3\\.6,by=0\\.1\\)',
  'hist(difference, breaks=seq(floor(min(difference)*10)/10, ceiling(max(difference)*10)/10, by=0.1)',
  code
)

# --- Replace "for (i in 1:50)" with assigned range ---
code <- gsub(
  'for\\s*\\(i\\s+in\\s+1:50\\)',
  paste0('for (i in ', ITER_START, ':', ITER_END, ')'),
  code
)

# --- Add iteration progress logging ---
code <- gsub(
  '(\\s*set\\.seed\\(i\\))',
  paste0('\\1\n  cat("  >>> Iteration", i, "of 50  [Task ', TASK_ID, ']",',
         ' format(Sys.time(), "%H:%M:%S"), "\\n")'),
  code
)

# --- Cut post-processing (keep only through loop close) ---
write_csv_line <- grep("^write\\.csv", code)[1]
if (!is.na(write_csv_line)) {
  close_braces <- grep("^}", code)
  loop_end <- max(close_braces[close_braces < write_csv_line])
  code <- code[1:loop_end]
}

# --- Write modified script to temp file and source it ---
cat("--- Running iterations", ITER_START, "to", ITER_END, "---\n\n")
tmp <- tempfile(fileext = ".R")
writeLines(code, tmp)

tryCatch({
  source(tmp, local = FALSE, echo = FALSE)
}, error = function(e) {
  cat("*** ERROR during execution:", conditionMessage(e), "\n")
  cat("*** Saving partial results anyway.\n\n")
})
file.remove(tmp)

# =====================================================================
# Save all result matrices to RDS
# =====================================================================
cat("\n--- Saving partial results ---\n")

all_objs <- ls(envir = .GlobalEnv)
result_matrices <- list()
for (obj_name in all_objs) {
  obj <- get(obj_name, envir = .GlobalEnv)
  if (is.matrix(obj) && is.numeric(obj) && (nrow(obj) > 1 || ncol(obj) > 1)) {
    result_matrices[[obj_name]] <- obj
  }
}

outfile <- file.path(PARTIAL_DIR,
                     paste0("partial_", SCRIPT_NAME, "_", TASK_ID, ".rds"))
saveRDS(result_matrices, outfile)

cat("  Saved", length(result_matrices), "matrices to:\n  ", outfile, "\n")
cat("  Completed at:", format(Sys.time()), "\n\n")
