#!/bin/bash
#SBATCH --job-name=ext_part_a
#SBATCH --partition=general
#SBATCH --mem=16G
#SBATCH --time=02:00:00
#SBATCH --array=1-6
#SBATCH --output=logs/part_a_%a.out
#SBATCH --error=logs/part_a_%a.err

# ============================================================
# Part A: Heterogeneity Analysis (Extensions 1-6)
# Single-click execution: sbatch run_part_a.sh
# ============================================================

# Create logs directory
mkdir -p logs

# Get the base directory (where this script lives)
BASE_DIR="$SLURM_SUBMIT_DIR"

# Map array task ID to extension directory
EXT_DIR="${BASE_DIR}/extension_${SLURM_ARRAY_TASK_ID}"

echo "============================================"
echo "Running Extension ${SLURM_ARRAY_TASK_ID}"
echo "Directory: ${EXT_DIR}"
echo "Start time: $(date)"
echo "============================================"

# Load R module (adjust for your cluster)
module load r/4.3.1 2>/dev/null || module load R 2>/dev/null || true

# Create output directory
mkdir -p "${EXT_DIR}/output"

# Run the extension
cd "${EXT_DIR}"
Rscript "extension_${SLURM_ARRAY_TASK_ID}.R" "$BASE_DIR"

echo "============================================"
echo "Extension ${SLURM_ARRAY_TASK_ID} complete"
echo "End time: $(date)"
echo "Results in: ${EXT_DIR}/output/"
echo "============================================"
