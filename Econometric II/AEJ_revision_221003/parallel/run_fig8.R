###############################################################################
# run_fig8.R — Figure 8: Revenue-maximizing prices
###############################################################################

REPLICATION_DIR <- path.expand("~/Econometric II/AEJ_revision_221003")
OUTPUT_DIR  <- file.path(REPLICATION_DIR, "output")
FIGURES_DIR <- file.path(REPLICATION_DIR, "codes", "figures")
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)
setwd(file.path(REPLICATION_DIR, "data", "combined"))

cat("=== Figure 8 ===\n")
cat("Started:", format(Sys.time()), "\n\n")

suppressPackageStartupMessages({
  library(caret); library(glmnet); library(randomForest)
  library(pROC); library(dismo); library(gbm)
  library(InformationValue); library(dplyr)
  library(reshape2); library(ggplot2)
})

# --- Patch tuneRF for R 4.3+ ---
patched_tuneRF <- function(x, y,
    mtryStart = if(is.factor(y)) floor(sqrt(ncol(x))) else max(floor(ncol(x)/3),1),
    ntreeTry=50, stepFactor=2, improve=0.05, trace=TRUE, plot=TRUE, doBest=FALSE, ...) {
  if(stepFactor < 1) stop("stepFactor must be > 1")
  mtryStart <- max(1, mtryStart); classRF <- is.factor(y)
  errorOld <- if(classRF) {
    rf0 <- randomForest(x, y, mtry=mtryStart, ntree=ntreeTry, ...); mean(rf0$err.rate[,1])
  } else {
    rf0 <- randomForest(x, y, mtry=mtryStart, ntree=ntreeTry, ...); mean(rf0$mse)
  }
  oobError <- list(); oobError[[as.character(mtryStart)]] <- errorOld
  if(trace) cat("mtry =", mtryStart, " OOB error =", paste0(round(errorOld*100,2),"%"), "\n")
  for(direction in c("left","right")) {
    if(trace) cat("Searching", direction, "...\n")
    mtryCur <- mtryStart
    while(TRUE) {
      mtryNew <- if(direction=="left") max(1,floor(mtryCur/stepFactor)) else min(ncol(x),ceiling(mtryCur*stepFactor))
      if(mtryNew == mtryCur) break; mtryCur <- mtryNew
      errorCur <- if(classRF) {
        rfCur <- randomForest(x, y, mtry=mtryCur, ntree=ntreeTry, ...); mean(rfCur$err.rate[,1])
      } else {
        rfCur <- randomForest(x, y, mtry=mtryCur, ntree=ntreeTry, ...); mean(rfCur$mse)
      }
      oobError[[as.character(mtryCur)]] <- errorCur
      Improve <- 1 - errorCur/errorOld
      if(trace) cat("mtry =", mtryCur, "\tOOB error =", paste0(round(errorCur*100,2),"%"), "\n")
      if(Improve[1] > improve) errorOld <- errorCur else break
    }
  }
  mtries <- as.integer(names(oobError)); errors <- unlist(oobError)
  res <- cbind(mtry=mtries, OOBError=errors); res <- res[order(res[,1]),,drop=FALSE]
  if(plot) tryCatch(plot(res, xlab=expression(m[try]), ylab="OOB Error", type="o", log="x"), error=function(e) NULL)
  if(doBest) { bestMtry <- res[which.min(res[,2]),1]; return(randomForest(x,y,mtry=bestMtry,ntree=ntreeTry,...)) }
  return(res)
}
assignInNamespace("tuneRF", patched_tuneRF, ns="randomForest")

# --- Read and fix Figure_8.R ---
code <- readLines(file.path(FIGURES_DIR, "Figure_8.R"), warn = FALSE)

# Fix paths
code <- gsub('"/Users/JAE JOON LEE/Documents/([^"]+)"',
             paste0('"', OUTPUT_DIR, '/\\1"'), code)
code <- gsub('"C:/Users/JAE JOON LEE/Documents/([^"]+)"',
             paste0('"', OUTPUT_DIR, '/\\1"'), code)

# Fix best.m ties
code <- gsub(
  'best\\.m(\\d+)\\s*<-\\s*mtry(\\d+)\\[mtry(\\d+)\\[,\\s*2\\]\\s*==\\s*min\\(mtry(\\d+)\\[,\\s*2\\]\\),\\s*1\\]',
  'best.m\\1 <- mtry\\2[mtry\\3[, 2] == min(mtry\\4[, 2]), 1][1]',
  code)

# Fix histogram breaks
code <- gsub(
  'hist\\(difference,\\s*breaks=seq\\(-1\\.0,3\\.6,by=0\\.1\\)',
  'hist(difference, breaks=seq(floor(min(difference)*10)/10, ceiling(max(difference)*10)/10, by=0.1)',
  code)

tmp <- tempfile(fileext = ".R")
writeLines(code, tmp)
source(tmp, local = FALSE, echo = FALSE)
file.remove(tmp)

cat("\nFigure 8 complete at", format(Sys.time()), "\n")
