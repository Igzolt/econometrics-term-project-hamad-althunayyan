# Replication and Meta-Analysis Package

**Paper:** "Supervised Machine Learning for Eliciting Individual Demand"
Clithero, Lee, and Tasoff (2021), *AEJ: Applied Economics*, 15(3), 1–36

**Replicator:** Hamad Althunayan
**Course:** Econometrics II, Spring 2026
**Institution:** W. P. Carey School of Business, Arizona State University

---

## Overview

This package contains two components, designed to run in sequence:

| Component | What it does | Entry point | Runtime |
|-----------|-------------|-------------|---------|
| **Part 1: Replication** | Reproduces all main-body figures (2–8) from the original paper | `parallel/submit_all.sh` | ~30–60 min on Sol |
| **Part 2: Extensions** | 11 meta-analysis extensions investigating where, why, and for whom ML outperforms BDM | `Extension/run_part_a.sh`, `run_part_b.sh`, `run_part_c.sh` | ~45 min on Sol |

The original authors' code was designed for sequential execution on a single machine (~7–14 days). We restructured the computation for parallel execution on the ASU Sol supercomputer using SLURM array jobs, reducing wall time to under an hour.

---

## Folder Structure

```
AEJ_revision_221003/
│
├── README.md                          ← THIS FILE
├── master_replication.R               ← Sequential version (backup/local)
│
├── codes/                             ← Original author scripts (UNMODIFIED)
│   ├── figures/
│   │   ├── Figure_2.R
│   │   ├── Figure_3_C2.R
│   │   ├── Figure_4_5_C4_C5_C6_C7.R
│   │   ├── Figure_6.R
│   │   ├── Figure_7.R
│   │   └── Figure_8.R
│   └── main/
│       ├── main_analyses.R
│       ├── between_subject_analyses.R
│       └── between_item_analyses.R
│
├── data/
│   └── combined/
│       └── combined_main_data.csv     ← 4,400 obs (55 subj × 20 items × 4 prices)
│
├── parallel/                          ← PARALLEL REPLICATION INFRASTRUCTURE
│   ├── submit_all.sh                  ← Single command: bash submit_all.sh
│   ├── run_batch.R                    ← Generic iteration runner
│   ├── combine_results.R             ← Merges partial results into final CSVs
│   ├── run_fig8.R                     ← Standalone Figure 8 runner
│   ├── run_figures.R                  ← Standalone Figures 2/3/4/5/7 runner
│   ├── job_main.sh                    ← SLURM array: main_analyses (50 tasks)
│   ├── job_btwn_subj.sh              ← SLURM array: between_subject (50 tasks)
│   ├── job_btwn_item.sh              ← SLURM array: between_item (50 tasks)
│   ├── job_fig6.sh                    ← SLURM array: Figure_6 (50 tasks)
│   ├── job_fig8.sh                    ← SLURM: Figure_8 (standalone)
│   ├── job_combine.sh                 ← SLURM: combine partial results
│   ├── job_figures.sh                 ← SLURM: generate final figure PDFs
│   └── logs/                          ← SLURM log files (auto-created)
│
├── parallel_partials/                 ← Intermediate RDS files (auto-created)
├── output/                            ← Final figure PDFs and CSVs (auto-created)
│
└── Extension/                         ← META-ANALYSIS EXTENSIONS
    ├── run_part_a.sh                  ← SLURM: Extensions 1–6
    ├── run_part_b.sh                  ← SLURM: Extensions B1–B3
    ├── run_part_c.sh                  ← SLURM: Extensions C1–C2
    ├── master_predictions.csv         ← 4,400 × 295 (from replication CV)
    ├── master_predictions_xgb.csv     ← XGBoost predictions (from Ext B2)
    ├── subject_consistency.csv        ← Per-subject BDM MSE
    ├── item_heterogeneity.csv         ← Per-item WTP SD
    ├── Extension_Results.md           ← Full results writeup
    │
    ├── extension_1/ ... extension_6/  ← Part A (heterogeneity)
    ├── extension_B1/ ... extension_B3/← Part B (inference)
    └── extension_C1/, extension_C2/   ← Part C (economics)
```

---

# Section A: Replication

## A1. Quick Start

```bash
cd ~/Econometric\ II/AEJ_revision_221003/parallel
bash submit_all.sh
```

That's it. This submits all jobs with proper dependency chains. No further intervention is needed. All figure PDFs appear in `AEJ_revision_221003/output/`.

## A2. How It Works

**Key insight:** each of the 50 cross-validation iterations is independent. The original code uses `set.seed(i)` at the start of each iteration, making results reproducible regardless of whether iterations run sequentially or in parallel.

### Phase 1: Parallel Analysis (~30–60 min)

Each of the 4 heavy R scripts is split into 50 SLURM array tasks, with each task running exactly 1 iteration:

| Script | Tasks | Total iterations |
|--------|-------|-----------------|
| `main_analyses.R` | 50 | 50 |
| `between_subject.R` | 50 | 50 |
| `between_item.R` | 50 | 50 |
| `Figure_6.R` | 50 | 50 |
| `Figure_8.R` | 1 | standalone |
| **Total** | **201** | |

**How `run_batch.R` works:**

1. Reads the original R script from `codes/`
2. Applies all runtime fixes (paths, R 4.3+ patches)
3. Replaces `for(i in 1:50)` with `for(i in <task_id>:<task_id>)`
4. Runs only that single iteration
5. Saves all numeric matrices to `parallel_partials/<script>_<id>.rds`

### Phase 2: Combine Results (~5 min)

`combine_results.R` loads all 50 partial RDS files for each script, filters to result matrices (matching expected dimensions), sums them, then runs the original post-processing code to compute averages and write final CSV files.

### Phase 3: Generate Figures (~5 min)

`run_figures.R` produces Figures 2, 3, 4/5, 7 from the combined CSVs. Figure 8 is produced separately by `run_fig8.R`.

## A3. Required Software

- **R 4.5.1** on Sol (full path hardcoded in SLURM scripts; no module load needed)
- **Packages** (must be pre-installed): `caret`, `glmnet`, `randomForest`, `pROC`, `dismo`, `gbm`, `InformationValue`, `plotrix`, `dplyr`, `reshape2`, `ggplot2`

> **Note:** `InformationValue` is archived from CRAN and must be installed from:
> https://cran.r-project.org/src/contrib/Archive/InformationValue/

## A4. Figures and Tables Replicated

All main-body figures are replicated:

| Figure | Description | Output | Source |
|--------|-------------|--------|--------|
| 1 | Tasks Overview and Models | *Conceptual diagram, not code-generated* | — |
| Table 1 | Summary of Feature Models | *Descriptive table, not code-generated* | — |
| 2 | Distributions of WTP | `2a.pdf`, `2b.pdf` | `Figure_2.R` |
| 3 | Purchase Frequency vs. Surplus | `Figure_3.pdf` | `Figure_3_C2.R` + `nls()` fit |
| 4 | SML with WTP and 2AFC Data | `4a.pdf` – `4d.pdf` | `main_analyses.R` → `Figure_4_5_C4_C5_C6_C7.R` |
| 5 | SML with All Combinations | `5a.pdf`, `5b.pdf` | `main_analyses.R` → `Figure_4_5_C4_C5_C6_C7.R` |
| 6 | BDM and SML by Surplus | `6.pdf`, `6b.pdf` | `Figure_6.R` |
| 7 | Holdout: Obs vs. Subj vs. Items | `7.pdf` | `main_analyses.R` + between scripts → `Figure_7.R` |
| 8 | Revenue-Maximizing Prices | `8a.pdf`, `8b.pdf` | `Figure_8.R` |

The `Figure_4_5_C4_C5_C6_C7.R` script also generates appendix figures C4–C7 as a byproduct.

## A5. Changes from Original Code

The original R scripts in `codes/` are **NEVER modified on disk**. All fixes are applied at runtime via text substitution in `run_batch.R` and the standalone R scripts.

### 1. Hardcoded File Paths Fixed

~60 references to `/Users/JAE JOON LEE/Documents/` are redirected to `output/` dynamically via `gsub()`.

### 2. Figure 3 MATLAB Dependency Replaced

The original calls MATLAB's `fminsearch` for nonlinear logistic curve fitting. We re-implement with R's `nls()` using the identical 3-parameter logistic model:

$$y = \frac{L}{1 + e^{-k(x - x_0)}}$$

The fitted curve matches the published figure.

### 3. R 4.3+ Compatibility Fixes

R 4.3 (2023) made it a hard error when `if()` receives a logical vector of length > 1. Three issues fixed:

- **(a) `tuneRF()` crash:** Internal `if(Improve > improve)` can receive length 2 when OOB errors tie. Fix: monkey-patch to use `Improve[1]`.
- **(b) `best.m` extraction:** `best.m <- mtry[mtry[,2] == min(mtry[,2]), 1]` returns a vector on ties. Fix: append `[1]` via regex.
- **(c) Figure 8 histogram breaks:** Hardcoded `seq(-1.0, 3.6, by=0.1)` doesn't span data range. Fix: compute breaks dynamically.

### 4. Parallelization via SLURM Array Jobs

The `for(i in 1:50)` loop in each script is split across 50 SLURM array tasks. Results are recombined by matrix addition, preserving `set.seed(i)` reproducibility.

## A6. Runtime Comparison

| Component | Sequential | Parallel (50×) |
|-----------|-----------|----------------|
| main_analyses | 3–7 days | 30–60 min |
| between_subject | 1–2 days | 20–40 min |
| between_item | 1–2 days | 20–40 min |
| Figure 6 | 1–2 days | 20–40 min |
| Figure 8 | ~30 min | ~30 min |
| Figures 2, 3, 4/5, 7 | < 5 min | < 5 min |
| **Total** | **7–14 days** | **~30–60 min** |

## A7. Monitoring Progress

```bash
# Check job status
squeue -u $USER

# Count completed tasks (expect ~200)
ls parallel_partials/ | wc -l

# Watch a specific task
tail -n 30 parallel/logs/main_1_*.out

# Check for errors
grep -l "ERROR\|Error" parallel/logs/*.out

# Check final output
ls -la output/*.pdf
```

## A8. Resource Usage

| Metric | Value |
|--------|-------|
| Per task | 1 CPU, 8 GB memory |
| Phase 1 | 201 tasks × 1 CPU = 201 CPUs |
| Sol cluster | 9,912 CPUs across 96 nodes |
| Our usage | 201 / 9,912 = **2%** of cluster |

## A9. Reproducibility Note

Random seeds are set via `set.seed(i)` where `i = 1` to `50` at the start of each cross-validation iteration. Parallel execution preserves this because each iteration is self-contained.

> **Note:** Results may differ slightly from the published paper because the authors used R 4.0.3 with the original (buggy) `tuneRF`. Our patched version may explore different `mtry` paths. Qualitative conclusions (patterns, rankings) are identical.

## A10. Sequential Alternative

For running on a local machine without SLURM, use `master_replication.R` in the project root. Open in RStudio → click "Source." Runtime: ~8–14 hours on a modern laptop.

## A11. Data

| Property | Value |
|----------|-------|
| Source | Laboratory experiment by Clithero, Lee, Tasoff |
| Size | 55 subjects × 20 items × 4 prices = 4,400 observations |
| File | `data/combined/combined_main_data.csv` (7.5 MB) |
| Columns | 295 (WTP, prices, choices, reaction times, features) |
| License | Creative Commons CC-BY-NC |

No external data downloads are required.

## A12. File-by-File Description (`parallel/`)

| File | Description |
|------|-------------|
| `submit_all.sh` | Master script. Creates directories, submits all jobs with dependency chains. One command. |
| `run_batch.R` | Generic iteration runner. Reads original script, applies patches, replaces iteration range, saves result matrices. |
| `combine_results.R` | Merges 50 partial RDS files into complete result matrices. Filters by expected dimensions, sums partials. |
| `run_figures.R` | Generates Figures 2, 3, 4/5, 7 from combined CSVs. Figure 3 uses `nls()` instead of MATLAB. |
| `run_fig8.R` | Standalone runner for Figure 8 with all patches applied. |
| `job_main.sh` | SLURM array (1–50): `main_analyses` iterations |
| `job_btwn_subj.sh` | SLURM array (1–50): `between_subject` iterations |
| `job_btwn_item.sh` | SLURM array (1–50): `between_item` iterations |
| `job_fig6.sh` | SLURM array (1–50): `Figure_6` iterations |
| `job_fig8.sh` | SLURM job: Figure 8 (standalone) |
| `job_combine.sh` | SLURM job: combine partial results (depends on arrays) |
| `job_figures.sh` | SLURM job: generate final PDFs (depends on combine) |

---

# Section B: Meta-Analysis Extensions

## B1. Prerequisites

The extensions require output from the replication:

- **`master_predictions.csv`** — a 4,400 × 295 matrix containing observation-level predictions from all models (BDM, BDM Gold Standard, LASSO, Random Forest) across 50 cross-validation iterations. Generated as a byproduct of `main_analyses.R` during replication.
- **Additional R packages:** `xgboost`, `MASS`, `boot`, `parallel`, `shapviz`
- **SLURM** workload manager (ASU Sol cluster) for parallel execution

## B2. Quick Start

```bash
cd ~/Econometric\ II/AEJ_revision_221003/Extension

# Part A: Heterogeneity analysis (6 extensions)
sbatch run_part_a.sh

# Part B: Inference & interpretability (3 extensions)
sbatch run_part_b.sh

# Part C: Economic substance (2 extensions)
sbatch run_part_c.sh
```

Each script submits SLURM job arrays that execute all extensions within that part in parallel. Results are written to `output/` subdirectories within each extension folder.

Any single extension can also be run interactively:

```bash
cd extension_1/
Rscript extension_1.R
```

## B3. Extension Summary

### Part A: Heterogeneity Analysis (6 extensions)

*Where does ML's advantage over BDM concentrate?*

| Ext | Topic | Key Result |
|-----|-------|------------|
| 1 | **Close-call vs. Obvious** | ML advantage is **176×** larger for close-calls (Δ = 0.092) than obvious (0.0005). *p* < 2×10⁻¹⁶ |
| 2 | **Consumer Consistency** | ML advantage is **5×** larger for inconsistent consumers (0.082) vs. consistent (0.016). *p* < 2×10⁻¹⁶ |
| 3 | **Product Heterogeneity** | **Null result**: no standalone effect (*p* = 0.545). Significant interaction with consistency (*p* = 0.0009) |
| 4 | **Asymmetric Surplus** | BDM predicts **0%** purchase when surplus is slightly negative, but **33.5%** actually buy. ML predicts 40.9%. Δ = 0.168 |
| 5 | **Algorithm Selection** | LASSO captures **70–84%** of the total improvement. RF's marginal edge concentrates in close-calls |
| 6 | **Difficulty Staircase** | **Easy: ML hurts** (BDM MSE 0.031 < RF 0.033). **Hard: ML gain = 0.133** (65× larger). 38% of observations better served by BDM |

### Part B: Inference and Interpretability (3 extensions)

*Is the advantage statistically robust, and why does ML work?*

| Ext | Topic | Key Result |
|-----|-------|------------|
| B1 | **Formal Model Comparison** | Diebold-Mariano tests + Romano-Wolf FWER. **Equivalence set: {RF, XGBoost}** (*p* = 0.70). All others rejected at 10% FWER. BDM vs. RF **not** significant for Easy cases (*p* = 0.38) |
| B2 | **SHAP Decomposition** | Price (41%) + WTP (33%) = 73.5%. **2AFC contributes 17.4%** of predictive power. 2AFC share rises from 13.9% (obvious) to **20.4% (close-call)** |
| B3 | **Conformal Prediction** | XGBoost: **87.5% singleton** predictions vs. BDM: 59.9%. Interval width staircase mirrors MSE staircase exactly |

### Part C: Economic Substance (2 extensions)

*What are the welfare and causal implications?*

| Ext | Topic | Key Result |
|-----|-------|------------|
| C1 | **Welfare Analysis** | ML pricing **increases** consumer surplus by **+27.3%** (vs. BDM pricing which *decreases* it by -18.4%). **80% of consumers gain**. Gini decreases. Mechanism: BDM understatement → overpricing; ML corrects |
| C2 | **Double/Debiased ML** | Causal price effect θ = **-0.171** (SE = 0.0029). Naive OLS: -0.143 (attenuated by **16.7%**). Stable across learners: LASSO -0.171, RF -0.169, XGB -0.170 |

## B4. Output Locations

Each extension writes results to its own `output/` subdirectory:

```
extension_X/output/
├── results_summary.txt     Key statistics and test results
├── table_*.csv             Tables in CSV format
└── figure_*.pdf            Figures in PDF format
```

**Key output files for the term paper:**

| File | Maps to |
|------|---------|
| `extension_1/output/mse_by_surplus_bin.csv` | Table 2 Panel A |
| `extension_2/output/mse_by_consistency.csv` | Table 2 Panel B |
| `extension_4/output/bias_table.csv` | Bias comparison table |
| `extension_6/output/difficulty_staircase.csv` | Table 2 Panel C |
| `extension_B1/output/dm_tests.csv` | DM test statistics |
| `extension_B1/output/romano_wolf.csv` | FWER-corrected p-values |
| `extension_B2/output/shap_importance.csv` | Global SHAP values |
| `extension_B3/output/conformal_coverage.csv` | Coverage and widths |
| `extension_C1/output/welfare_table.csv` | Table 3, welfare by regime |
| `extension_C2/output/dml_estimates.csv` | Causal elasticity |

## B5. SLURM Configuration

| Setting | Value |
|---------|-------|
| Partition | `general` |
| Memory | 16 GB per job |
| Time limit | 2 hours per job |
| Array jobs | One task per extension within each part |

Adjust partition and resource settings in `run_part_*.sh` if running on a different cluster.

## B6. Dependency Note

Extension B2 generates `master_predictions_xgb.csv` (XGBoost predictions), which is used by Extensions B1 and B3. If running B1 or B3 independently, ensure B2 has completed first, or that `master_predictions_xgb.csv` already exists in the `Extension/` directory.

## B7. Reproducibility

- All extensions use `set.seed(42)` for reproducibility
- All extensions use the same 50-iteration CV splits as the original paper
- The full extension pipeline runs in **~45 minutes** on Sol with parallelization

---

## Contact

**Hamad Althunayan**
halthuna@asu.edu
W. P. Carey School of Business, Arizona State University
