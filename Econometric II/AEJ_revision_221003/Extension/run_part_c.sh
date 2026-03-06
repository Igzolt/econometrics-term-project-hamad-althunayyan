#!/bin/bash
#SBATCH --job-name=ext_part_c
#SBATCH --partition=general
#SBATCH --mem=16G
#SBATCH --time=02:00:00
#SBATCH --array=1-2
#SBATCH --output=logs/part_c_%a.out
#SBATCH --error=logs/part_c_%a.err

# ============================================================
# Part C: Economic Substance (Extensions C1-C2)
# Single-click execution: sbatch run_part_c.sh
# ============================================================

mkdir -p logs

BASE_DIR="$SLURM_SUBMIT_DIR"

EXT_DIR="${BASE_DIR}/extension_C${SLURM_ARRAY_TASK_ID}" 

echo "============================================"
echo "Running Extension C${SLURM_ARRAY_TASK_ID}"
echo "Directory: ${EXT_DIR}"
echo "Start time: $(date)"
echo "============================================"

module load r/4.3.1 2>/dev/null || module load R 2>/dev/null || true

mkdir -p "${EXT_DIR}/output"

cd "${EXT_DIR}"
Rscript "extension_C${SLURM_ARRAY_TASK_ID}.R" "$BASE_DIR"

echo "============================================"
echo "Extension C${SLURM_ARRAY_TASK_ID} complete"
echo "End time: $(date)"
echo "Results in: ${EXT_DIR}/output/"
echo "============================================"
