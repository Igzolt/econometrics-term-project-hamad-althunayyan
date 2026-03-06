#!/bin/bash
###############################################################################
# submit_all.sh — Launch parallel replication on Sol via SLURM
#
# USAGE:
#   cd ~/Econometric\ II/AEJ_revision_221003/parallel
#   bash submit_all.sh
#
# ARCHITECTURE:
#   Phase 1 (parallel): 4 array jobs × 50 tasks each = 200 tasks
#                        + 1 standalone Figure 8 job = 201 total
#           Each task runs exactly 1 of the 50 cross-validation iterations.
#   Phase 2 (sequential): Combine partial results → final CSVs
#   Phase 3 (sequential): Generate all figure PDFs
#
# RESOURCES: 201 cores, ~1.6 TB memory total (8 GB each), 2% of Sol
# RUNTIME:   ~30-60 minutes wall time (vs ~7 days sequential)
#
# MONITOR:
#   squeue -u $USER                    # job status
#   ls parallel_partials/ | wc -l      # count completed tasks (expect 200)
#   cat logs/main_1_*.out              # check task 1 of main_analyses
#   ls output/*.pdf                    # check final figures
###############################################################################

set -e

# Navigate to parallel directory
PARALLEL_DIR=~/Econometric\ II/AEJ_revision_221003/parallel
cd "$PARALLEL_DIR"

# Create required directories
mkdir -p logs
mkdir -p ~/Econometric\ II/AEJ_revision_221003/parallel_partials
mkdir -p ~/Econometric\ II/AEJ_revision_221003/output

echo "=============================================="
echo "  PARALLEL REPLICATION — Clithero, Lee, Tasoff (2021)"
echo "  Submitting to Sol SLURM cluster"
echo "  Time: $(date)"
echo "=============================================="
echo ""

# ---- Phase 1: Submit all independent analysis jobs ----
echo "Phase 1: Submitting 4 array jobs (50 tasks each) + Figure 8"
echo ""

JOB_MAIN=$(sbatch --parsable job_main.sh)
echo "  main_analyses [50 tasks]:        Job $JOB_MAIN"

JOB_BTWN_SUBJ=$(sbatch --parsable job_btwn_subj.sh)
echo "  between_subject [50 tasks]:      Job $JOB_BTWN_SUBJ"

JOB_BTWN_ITEM=$(sbatch --parsable job_btwn_item.sh)
echo "  between_item [50 tasks]:         Job $JOB_BTWN_ITEM"

JOB_FIG6=$(sbatch --parsable job_fig6.sh)
echo "  Figure_6 [50 tasks]:             Job $JOB_FIG6"

JOB_FIG8=$(sbatch --parsable job_fig8.sh)
echo "  Figure_8 [standalone]:           Job $JOB_FIG8"

echo ""

# ---- Phase 2: Combine results (waits for all Phase 1 jobs) ----
echo "Phase 2: Submitting combine job (depends on Phase 1)"

DEPS="afterok:${JOB_MAIN}:${JOB_BTWN_SUBJ}:${JOB_BTWN_ITEM}:${JOB_FIG6}"
JOB_COMBINE=$(sbatch --parsable --dependency=$DEPS job_combine.sh)
echo "  Combine results:                 Job $JOB_COMBINE"

echo ""

# ---- Phase 3: Generate final figures (waits for combine + Figure 8) ----
echo "Phase 3: Submitting figure generation (depends on Phase 2 + Figure 8)"

DEPS2="afterok:${JOB_COMBINE}:${JOB_FIG8}"
JOB_FIGURES=$(sbatch --parsable --dependency=$DEPS2 job_figures.sh)
echo "  Generate figures:                Job $JOB_FIGURES"

echo ""
echo "=============================================="
echo "  All jobs submitted!"
echo ""
echo "  Phase 1: 201 tasks running in parallel     (~30-60 min)"
echo "  Phase 2: Combine results                   (~5 min)"
echo "  Phase 3: Generate figure PDFs              (~5 min)"
echo ""
echo "  Total estimated wall time: ~30-60 minutes"
echo ""
echo "  Monitor:  squeue -u $USER"
echo "  Progress: ls ~/Econometric\ II/AEJ_revision_221003/parallel_partials/ | wc -l"
echo "            (expect 200 files when Phase 1 is complete)"
echo "  Logs:     ls logs/"
echo "  Output:   ls ~/Econometric\ II/AEJ_revision_221003/output/*.pdf"
echo "=============================================="
