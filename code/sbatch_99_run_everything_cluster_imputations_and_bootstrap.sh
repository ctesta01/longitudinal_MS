#!/bin/bash
#SBATCH -N 1
#SBATCH --ntasks=1
#SBATCH --array=1-1000
#SBATCH --time=1:00:00
#SBATCH --mem-per-cpu=20GB
#SBATCH --job-name=longitudinal
#SBATCH --error=sbatch-out/%x_%A_%a.err
#SBATCH --output=sbatch-out/%x_%A_%a.out

module load R

srun Rscript 99_run_everything_cluster_imputations_and_bootstrap.R ${SLURM_ARRAY_TASK_ID}
