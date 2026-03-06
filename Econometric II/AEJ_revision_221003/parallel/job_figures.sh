#!/bin/bash
#SBATCH --job-name=rep_figures
#SBATCH --output=logs/figures_%j.out
#SBATCH --error=logs/figures_%j.err
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem=4G
#SBATCH --time=0-01:00:00

echo "=== Generating remaining figures ==="
echo "Started: $(date)"
cd ~/Econometric\ II/AEJ_revision_221003/parallel
/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore run_figures.R
echo "Finished: $(date)"
