#!/bin/bash
# Full bootstrap for one condition as a SLURM array: 20 tasks x 50 replicates
# = 1,000 replicates, each task on 4 cores. Replicates are seeded by number,
# so the result does not depend on how the work is split.
# Submit from the repo root, e.g.:
#   sbatch --account=<your_account> --export=ALL,COND=sepsis slurm/bootstrap_array.sbatch
#   sbatch --account=<your_account> --export=ALL,COND=heart_failure slurm/bootstrap_array.sbatch
# Then combine:  Rscript scripts/07_summarise_bootstrap.R
#SBATCH --job-name=hosp-boot
#SBATCH --partition=standard
#SBATCH --array=1-20
#SBATCH --cpus-per-task=4
#SBATCH --mem=8G
#SBATCH --time=00:30:00
#SBATCH --output=logs/boot_%A_%a.out
module load R/4.4.0
cd "$SLURM_SUBMIT_DIR"
COND=${COND:-sepsis}; ERA=${ERA:-2021-2023}; PER=50
START=$(( (SLURM_ARRAY_TASK_ID - 1) * PER + 1 ))
Rscript scripts/06_bootstrap.R "$COND" "$ERA" "$PER" "$START" "$SLURM_CPUS_PER_TASK"
