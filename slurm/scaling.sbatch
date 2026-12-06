#!/bin/bash
# One timing run for the parallel-scaling study: 64 sepsis replicates on
# $SLURM_CPUS_PER_TASK cores. Submitted by slurm/submit_scaling.sh.
#SBATCH --job-name=hosp-scale
#SBATCH --partition=standard
#SBATCH --mem=16G
#SBATCH --time=01:00:00
#SBATCH --output=logs/scale_%j.out
module load R/4.4.0
cd "$SLURM_SUBMIT_DIR"
Rscript scripts/06_bootstrap.R sepsis 2021-2023 64 9001 "$SLURM_CPUS_PER_TASK"
