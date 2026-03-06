#!/bin/bash
#SBATCH --job-name=rep_combine
#SBATCH --output=logs/combine_%j.out
#SBATCH --error=logs/combine_%j.err
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=1
#SBATCH --mem=8G
#SBATCH --time=0-01:00:00

echo "=== Combining all partial results ==="
echo "Started: $(date)"
cd ~/Econometric\ II/AEJ_revision_221003/parallel

/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore combine_results.R main_analyses
/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore combine_results.R between_subject_analyses
/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore combine_results.R between_item_analyses
/packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript --no-save --no-restore combine_results.R Figure_6

echo "Finished: $(date)"
