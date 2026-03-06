#!/bin/bash
#SBATCH --job-name=rep_main
#SBATCH --array=1-50
#SBATCH --output=logs/main_%a_%j.out
#SBATCH --error=logs/main_%a_%j.err
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem=8G
#SBATCH --time=0-06:00:00

# Each of 50 tasks runs 1 iteration of main_analyses.R
ITER_START=$SLURM_ARRAY_TASK_ID
ITER_END=$SLURM_ARRAY_TASK_ID

echo "=== main_analyses: Task ${SLURM_ARRAY_TASK_ID}, iteration ${ITER_START} ==="
echo "Started: $(date)"

SCRIPT=~/Econometric\ II/AEJ_revision_221003/codes/main/main_analyses.R
cd ~/Econometric\ II/AEJ_revision_221003/parallel

/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore run_batch.R \
  "$SCRIPT" $ITER_START $ITER_END $SLURM_ARRAY_TASK_ID

echo "Finished: $(date)"
