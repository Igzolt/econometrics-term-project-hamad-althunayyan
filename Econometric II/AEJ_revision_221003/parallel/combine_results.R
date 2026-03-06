###############################################################################
# combine_results.R — Merge partial iteration batches & run post-processing
#
# USAGE:
#   Rscript combine_results.R <script_name>
#
# FIX: Only combines matrices that have consistent dimensions across all
# partial files (i.e., the pre-allocated result matrices). Intermediate
# objects from model fitting are excluded.
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("Usage: Rscript combine_results.R <script_name>")

SCRIPT_NAME <- args[1]

cat("==============================================================\n")
cat("  COMBINING RESULTS: ", SCRIPT_NAME, "\n")
cat("  Started:           ", format(Sys.time()), "\n")
cat("==============================================================\n\n")

REPLICATION_DIR <- path.expand("~/Econometric II/AEJ_revision_221003")
DATA_DIR    <- file.path(REPLICATION_DIR, "data", "combined")
CODES_DIR   <- file.path(REPLICATION_DIR, "codes")
OUTPUT_DIR  <- file.path(REPLICATION_DIR, "output")
PARTIAL_DIR <- file.path(REPLICATION_DIR, "parallel_partials")

setwd(DATA_DIR)

# Load required packages for post-processing
suppressPackageStartupMessages({
  library(plotrix)   # for std.error()
  library(dplyr)
  library(reshape2)
  library(ggplot2)
})

# --- Define expected result matrix dimensions per script ---
expected_dims <- list(
  "main_analyses"            = list(c(50, 20), c(20, 27)),
  "between_subject_analyses" = list(c(50, 24), c(24, 27)),
  "between_item_analyses"    = list(c(50, 24), c(24, 27)),
  "Figure_6"                 = list(c(440, 50))
)

valid_dims <- expected_dims[[SCRIPT_NAME]]
if (is.null(valid_dims)) stop("Unknown script: ", SCRIPT_NAME)

cat("  Expected result matrix dimensions:\n")
for (d in valid_dims) cat("    ", d[1], "x", d[2], "\n")
cat("\n")

# --- Find and load all partial files ---
pattern <- paste0("partial_", SCRIPT_NAME, "_.*\\.rds$")
partial_files <- sort(list.files(PARTIAL_DIR, pattern = pattern, full.names = TRUE))

if (length(partial_files) == 0) {
  stop("No partial files found matching: ", pattern, " in ", PARTIAL_DIR)
}
cat("  Found", length(partial_files), "partial files.\n\n")

# --- Load first partial and identify result matrices ---
first <- readRDS(partial_files[1])

is_result_matrix <- function(mat) {
  if (!is.matrix(mat) || !is.numeric(mat)) return(FALSE)
  dims <- c(nrow(mat), ncol(mat))
  for (d in valid_dims) {
    if (all(dims == d)) return(TRUE)
  }
  return(FALSE)
}

result_names <- names(Filter(is_result_matrix, first))
cat("  Result matrices found:", length(result_names), "\n")
cat("  Skipped non-result objects:",
    length(first) - length(result_names), "\n\n")

# --- Combine: add all partial result matrices together ---
combined <- list()
for (nm in result_names) {
  combined[[nm]] <- first[[nm]]
}

for (f in partial_files[-1]) {
  partial <- readRDS(f)
  for (nm in result_names) {
    if (nm %in% names(partial) && is_result_matrix(partial[[nm]])) {
      combined[[nm]] <- combined[[nm]] + partial[[nm]]
    }
  }
}

# --- Assign all combined matrices to global environment ---
for (nm in names(combined)) {
  assign(nm, combined[[nm]], envir = .GlobalEnv)
}
cat("  Combined", length(combined), "result matrices.\n\n")

# --- Verify: check that iteration rows/cols are filled ---
check_mat <- combined[[1]]
dims <- c(nrow(check_mat), ncol(check_mat))
if (dims[1] == 50 || dims[1] == 440) {
  filled <- sum(rowSums(abs(check_mat)) > 0)
  cat("  Verification:", filled, "of", dims[1], "rows filled",
      "(matrix:", names(combined)[1], ")\n\n")
} else if (dims[2] == 50) {
  filled <- sum(colSums(abs(check_mat)) > 0)
  cat("  Verification:", filled, "of", dims[2], "cols filled",
      "(matrix:", names(combined)[1], ")\n\n")
}

# =====================================================================
# Run post-processing from the original script
# =====================================================================
cat("--- Running post-processing ---\n\n")

script_map <- list(
  "main_analyses"           = file.path(CODES_DIR, "main", "main_analyses.R"),
  "between_subject_analyses"= file.path(CODES_DIR, "main", "between_subject_analyses.R"),
  "between_item_analyses"   = file.path(CODES_DIR, "main", "between_item_analyses.R"),
  "Figure_6"                = file.path(CODES_DIR, "figures", "Figure_6.R")
)

original_path <- script_map[[SCRIPT_NAME]]

code <- readLines(original_path, warn = FALSE)

# Fix hardcoded paths
code <- gsub('"/Users/JAE JOON LEE/Documents/([^"]+)"',
             paste0('"', OUTPUT_DIR, '/\\1"'), code)
code <- gsub('"C:/Users/JAE JOON LEE/Documents/([^"]+)"',
             paste0('"', OUTPUT_DIR, '/\\1"'), code)

# Extract only post-processing code (after the for loop ends)
write_csv_lines <- grep("^write\\.csv", code)
close_braces <- grep("^}", code)

if (SCRIPT_NAME == "Figure_6") {
  bdm_line <- grep("BDM_row\\s*=", code)
  if (length(bdm_line) > 0) {
    loop_end <- max(close_braces[close_braces < bdm_line[1]])
    post_code <- code[(loop_end + 1):length(code)]
  } else {
    stop("Could not find Figure_6 post-processing start")
  }
} else {
  if (length(write_csv_lines) > 0) {
    first_write <- write_csv_lines[1]
    loop_end <- max(close_braces[close_braces < first_write])
    post_code <- code[(loop_end + 1):length(code)]
  } else {
    stop("Could not find post-processing code")
  }
}

# Remove library() calls (already loaded)
post_code <- gsub("^library\\(", "#library(", post_code)

cat("  Running", length(post_code), "lines of post-processing...\n")
tmp <- tempfile(fileext = ".R")
writeLines(post_code, tmp)
tryCatch({
  source(tmp, local = FALSE, echo = FALSE)
  cat("  Post-processing complete.\n\n")
}, error = function(e) {
  cat("  *** ERROR in post-processing:", conditionMessage(e), "\n\n")
})
file.remove(tmp)

cat("==============================================================\n")
cat("  COMBINE COMPLETE: ", SCRIPT_NAME, "\n")
cat("  Finished:         ", format(Sys.time()), "\n")
cat("==============================================================\n")
