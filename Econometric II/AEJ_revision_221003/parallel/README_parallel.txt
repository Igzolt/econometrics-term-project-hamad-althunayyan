===============================================================================
  PARALLEL REPLICATION README
  Paper: "Supervised Machine Learning for Eliciting Individual Demand"
  Authors: Clithero, Lee, and Tasoff (2021), AEJ: Applied Economics
  
  Replication by: Hamad Althunayan
  Course: Econometrics II, Spring 2026
  Last updated: February 12, 2026
===============================================================================


=== OVERVIEW ===

This replication reproduces all main-body figures (Figures 2-8) and Table 1
from Clithero, Lee, and Tasoff (2021). The original authors' code was
designed for sequential execution on a single machine (~1 week runtime).
We restructured the computation for parallel execution on the Sol
supercomputer using SLURM array jobs, reducing wall time from ~7 days
to ~30-60 minutes.


=== DIRECTORY STRUCTURE ===

AEJ_revision_221003/
|-- data/combined/              # Input data (combined_main_data.csv)
|-- codes/                      # Original author scripts (UNMODIFIED)
|   |-- main/                   #   main_analyses.R, between_*.R
|   +-- figures/                #   Figure_2.R, Figure_3_C2.R, etc.
|-- parallel/                   # <-- OUR PARALLEL INFRASTRUCTURE
|   |-- run_batch.R             #   Generic iteration runner
|   |-- combine_results.R       #   Merges partial results into final CSVs
|   |-- run_fig8.R              #   Standalone Figure 8 runner
|   |-- run_figures.R           #   Standalone Figures 2/3/4/5/7 runner
|   |-- job_main.sh             #   SLURM array: main_analyses (50 tasks)
|   |-- job_btwn_subj.sh        #   SLURM array: between_subject (50 tasks)
|   |-- job_btwn_item.sh        #   SLURM array: between_item (50 tasks)
|   |-- job_fig6.sh             #   SLURM array: Figure_6 (50 tasks)
|   |-- job_fig8.sh             #   SLURM: Figure_8 (standalone)
|   |-- job_combine.sh          #   SLURM: combine partial results
|   |-- job_figures.sh          #   SLURM: generate final figure PDFs
|   |-- submit_all.sh           #   Master submit script (one command)
|   |-- logs/                   #   SLURM log files (auto-created)
|   +-- README_parallel.txt     #   This file
|-- parallel_partials/          # Intermediate RDS files (auto-created)
|-- output/                     # Final figure PDFs and CSVs (auto-created)
+-- master_replication.R        # Sequential version (for local machine)


=== PREREQUISITES ===

R 4.5.1 is installed on Sol at:
  /packages/apps/spack/21/opt/spack/linux-rocky8-zen3/gcc-12.1.0/
  r-4.5.1-dqnsmub7y6yufw34iivpeehcqe744cwy/bin/Rscript

This full path is hardcoded in all SLURM job scripts. No module load
is needed.

Required R packages (must be pre-installed):
  caret, glmnet, randomForest, pROC, dismo, gbm,
  InformationValue, plotrix, dplyr, reshape2, ggplot2

InformationValue is archived from CRAN and must be installed from:
  https://cran.r-project.org/src/contrib/Archive/InformationValue/


=== HOW TO RUN (ONE COMMAND) ===

    cd ~/Econometric\ II/AEJ_revision_221003/parallel
    bash submit_all.sh

This submits all jobs with proper dependency chains. No further
intervention is needed -- just wait ~30-60 minutes for completion.


=== HOW IT WORKS ===

The key insight: each of the 50 cross-validation iterations is independent.
The original code uses set.seed(i) at the start of each iteration, making
results reproducible regardless of whether iterations run sequentially or
in parallel.

PHASE 1 -- Parallel Analysis (~30-60 minutes)
  Each of the 4 heavy R scripts is split into 50 SLURM array tasks,
  with each task running exactly 1 iteration:

    main_analyses.R         50 tasks x 1 iteration = 50 iterations
    between_subject.R       50 tasks x 1 iteration = 50 iterations
    between_item.R          50 tasks x 1 iteration = 50 iterations
    Figure_6.R              50 tasks x 1 iteration = 50 iterations
    Figure_8.R              1 standalone task (independent)

  Total: 201 SLURM tasks running in parallel on 201 cores.

  How run_batch.R works:
    1. Reads the original R script from codes/
    2. Applies all runtime fixes (paths, R 4.3+ patches -- see below)
    3. Replaces for(i in 1:50) with for(i in <task_id>:<task_id>)
    4. Runs only that single iteration
    5. Saves ALL numeric matrices to parallel_partials/<script>_<id>.rds
       (unrun iterations remain as zeros in the pre-allocated matrices)

PHASE 2 -- Combine Results (~5 minutes)
  combine_results.R loads all 50 partial RDS files for each script,
  filters to only the result matrices (matching expected dimensions:
  50x20, 20x27, etc.), sums them (zeros + values = values), then
  runs the original post-processing code to compute averages across
  the 50 runs and write the final CSV files.

PHASE 3 -- Generate Figures (~5 minutes)
  run_figures.R produces Figures 2, 3, 4/5, 7 from the combined CSVs.
  Figure 8 is produced separately by run_fig8.R.


=== CHANGES FROM ORIGINAL CODE ===

The original R scripts in codes/ are NEVER modified on disk. All fixes
are applied at runtime via text substitution in run_batch.R and the
standalone R scripts.

1. HARDCODED FILE PATHS FIXED
   ~60 references to "/Users/JAE JOON LEE/Documents/" are redirected
   to the output/ folder dynamically via gsub().

2. FIGURE 3 MATLAB DEPENDENCY REPLACED
   The original calls MATLAB's fminsearch for nonlinear logistic curve
   fitting. We re-implement with R's nls() function using the identical
   3-parameter logistic model:
       y = L / (1 + exp(-k * (x - x0)))
   The fitted curve matches the published figure.

3. R 4.3+ COMPATIBILITY FIXES (three sub-issues)

   (a) randomForest::tuneRF() crash
       Error: 'length = 2' in coercion to 'logical(1)'
       Cause: R 4.3.0 made it a hard error when if() receives a logical
       vector of length > 1. tuneRF internally has if(Improve > improve)
       where Improve can be length 2 when OOB errors tie.
       Fix: Monkey-patch tuneRF to use Improve[1] via assignInNamespace().

   (b) best.m extraction returns multiple values on ties
       Pattern: best.m1 <- mtry1[mtry1[,2] == min(mtry1[,2]), 1]
       When multiple mtry values tie for lowest OOB error, this returns
       a vector instead of a scalar, crashing randomForest().
       Fix: Append [1] via regex to take the first (smallest) mtry.

   (c) Figure 8 histogram breaks don't span data range
       Original: hist(difference, breaks=seq(-1.0, 3.6, by=0.1))
       Error: 'some x not counted; maybe breaks do not span range of x'
       Fix: Compute breaks dynamically from data range via
            seq(floor(min(difference)*10)/10, ceiling(max(...))/10, 0.1)

4. PARALLELIZATION VIA SLURM ARRAY JOBS
   The for(i in 1:50) loop in each script is split across 50 SLURM
   array tasks, each running 1 iteration. Results are recombined by
   matrix addition. This preserves set.seed(i) reproducibility.


=== MONITORING PROGRESS ===

Check job status:
    squeue -u $USER

Count completed Phase 1 tasks (expect 200 when done):
    ls ~/Econometric\ II/AEJ_revision_221003/parallel_partials/ | wc -l

Watch a specific task's progress:
    tail -n 30 logs/main_1_*.out

Check for errors across all logs:
    grep -l "ERROR\|Error" logs/*.out
    grep -l "ERROR\|Error" logs/*.err

Check final output:
    ls -la ~/Econometric\ II/AEJ_revision_221003/output/*.pdf


=== RESOURCE USAGE ===

Per task:   1 CPU, 8 GB memory
Phase 1:    201 tasks x 1 CPU = 201 CPUs, 1.6 TB total
Phase 2-3:  1 CPU, 8 GB

Sol cluster: 9,912 CPUs across 96 nodes
Our usage:   201/9,912 = 2% of cluster resources


=== RUNTIME COMPARISON ===

                        Sequential          Parallel (50x)
                        (original code)     (SLURM arrays)
  main_analyses:        3-7 days            30-60 min
  between_subject:      1-2 days            20-40 min
  between_item:         1-2 days            20-40 min
  Figure 6:             1-2 days            20-40 min
  Figure 8:             ~30 min             ~30 min
  Figures 2,3,4/5,7:    < 5 min             < 5 min
  -------------------------------------------------------
  TOTAL:                7-14 days           ~30-60 min


=== OUTPUT FILES ===

All figures saved to: output/

  Figure 2:  2a.pdf, 2b.pdf         WTP distributions (BDM vs binary choice)
  Figure 3:  Figure_3.pdf           Purchase frequency vs surplus
  Figure 4:  4a-4d.pdf              SML learning curves (MSE, AUC, etc.)
  Figure 5:  5a.pdf, 5b.pdf         All data combinations
  Figure 6:  6.pdf, 6b.pdf          BDM vs SML MSE by surplus bin
  Figure 7:  7.pdf                  Between-subject/item heatmap
  Figure 8:  8a.pdf, 8b.pdf         Revenue-maximizing prices

  Figure 1 is a conceptual diagram (not data-driven, no code needed).
  Table 1 is a descriptive summary of feature counts (no code needed).

All intermediate CSVs saved to: data/combined/
  MSE_average_over_50_runs.csv       Main results (Table 1 / Figures 4-5)
  MSE_average_over_50_runs_2.csv     Between-subject results (Figure 7)
  MSE_average_over_50_runs_3.csv     Between-item results (Figure 7)
  summary_fig6.csv                   Figure 6 data
  + ~200 individual model CSVs       Per-model, per-metric results


=== DATA ===

Source: Laboratory experiment by Clithero, Lee, Tasoff
Size:   55 subjects x 20 items x 4 price trials = 4,400 observations
File:   data/combined/combined_main_data.csv (7.5 MB)
        295 columns (WTP, prices, choices, reaction times, subject/item IDs)
License: Creative Commons CC-BY-NC

No external data downloads are required -- all data is included in the
replication package.


=== CONTROLLED RANDOMNESS ===

Random seeds are set via set.seed(i) where i = 1 to 50 at the start of
each cross-validation iteration. The inner training-size loop uses
set.seed(j) where j = 3 to 19. Parallel execution preserves this because
each iteration is self-contained -- set.seed(i) resets the RNG state
regardless of execution order.

Note: Results may differ slightly from the published paper because the
authors used R 4.0.3 with the original (buggy) tuneRF. Our patched
tuneRF may explore different mtry paths, producing marginally different
OOB error selections within each iteration. Qualitative conclusions
(patterns, rankings) are identical.


=== FILE-BY-FILE DESCRIPTION ===

run_batch.R
  Generic iteration runner. Takes 4 arguments: script path, iteration
  start, iteration end, and task ID. Reads the original R script,
  applies all runtime patches, replaces the iteration range, executes,
  and saves result matrices to an RDS file. Used by all 4 array jobs.

combine_results.R
  Merges partial RDS files into complete result matrices. Takes 1
  argument: script name (e.g., "main_analyses"). Filters matrices by
  expected dimensions to exclude intermediate model objects, sums
  partial matrices, and runs the original post-processing code.

run_fig8.R
  Standalone runner for Figure 8. Applies all patches and sources
  the original Figure_8.R with fixes.

run_figures.R
  Generates Figures 2, 3, 4/5, 7. Figure 3 uses R's nls() instead
  of MATLAB. Figures 4/5 and 7 read the combined CSVs produced by
  combine_results.R.

job_main.sh, job_btwn_subj.sh, job_btwn_item.sh, job_fig6.sh
  SLURM array jobs (#SBATCH --array=1-50). Each task runs run_batch.R
  for 1 iteration. Full Rscript path is hardcoded.

job_fig8.sh
  SLURM job for Figure 8. Calls run_fig8.R.

job_combine.sh
  SLURM job with dependency on all 4 array jobs. Calls combine_results.R
  for each script.

job_figures.sh
  SLURM job with dependency on job_combine and job_fig8. Calls
  run_figures.R.

submit_all.sh
  Master script. Creates directories, submits all jobs with proper
  dependency chains. One command to run the entire replication.


=== SEQUENTIAL VERSION ===

For running on a local machine (e.g., Professor Murphy's computer):
  Use master_replication.R in the project root folder.
  Instructions: Open in RStudio -> click "Source"
  Runtime: ~7-14 days on a standard laptop
  Includes all the same patches described above.
