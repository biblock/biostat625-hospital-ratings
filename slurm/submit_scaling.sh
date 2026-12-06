#!/bin/bash
# Submit the scaling study: the same 64 replicates on 1, 2, 4, 8, 16 and 32
# cores. Timings are appended to results/boot_timing.csv.
#   bash slurm/submit_scaling.sh <your_account>
mkdir -p logs
for c in 1 2 4 8 16 32; do
  sbatch --account="$1" --cpus-per-task="$c" slurm/scaling.sbatch
done
