#!/bin/bash
#SBATCH --job-name=ext_part_b
#SBATCH --partition=general
#SBATCH --mem=16G
#SBATCH --time=02:00:00
#SBATCH --array=1-3
#SBATCH --output=logs/part_b_%a.out
#SBATCH --error=logs/part_b_%a.err

# ============================================================
# Part B: Inference & Interpretability (Extensions B1-B3)
# Single-click execution: sbatch run_part_b.sh
# NOTE: B2 generates XGBoost predictions used by B1 and B3.
#       If predictions_xgb/ already exists, all three run independently.
# ============================================================

mkdir -p logs

BASE_DIR="$SLURM_SUBMIT_DIR"

# Map array task to extension
EXT_DIR="${BASE_DIR}/extension_B${SLURM_ARRAY_TASK_ID}"

echo "============================================"
echo "Running Extension B${SLURM_ARRAY_TASK_ID}"
echo "Directory: ${EXT_DIR}"
echo "Start time: $(date)"
echo "============================================"

module load r/4.3.1 2>/dev/null || module load R 2>/dev/null || true

mkdir -p "${EXT_DIR}/output"

cd "${EXT_DIR}"
Rscript "extension_B${SLURM_ARRAY_TASK_ID}.R" "$BASE_DIR"

echo "============================================"
echo "Extension B${SLURM_ARRAY_TASK_ID} complete"
echo "End time: $(date)"
echo "Results in: ${EXT_DIR}/output/"
echo "============================================"
