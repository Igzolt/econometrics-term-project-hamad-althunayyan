#!/bin/bash
#SBATCH --job-name=rep_fig8
#SBATCH --output=logs/fig8_%j.out
#SBATCH --error=logs/fig8_%j.err
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem=8G
#SBATCH --time=0-04:00:00

echo "=== Figure 8 ==="
echo "Started: $(date)"
cd ~/Econometric\ II/AEJ_revision_221003/parallel
/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore run_fig8.R
echo "Finished: $(date)"
