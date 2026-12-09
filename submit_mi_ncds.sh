#!/bin/bash -l
#$ -S /bin/bash
#$ -N ncds_mi
#$ -cwd
#$ -j y
#$ -o logs/ncds_mi_$JOB_ID.log
#$ -l h_rt=24:00:00
#$ -l mem=8G
#$ -l tmpfs=10G
#$ -pe smp 1
#$ -m be

# ---- environment ----
module -f unload compilers mpi gcc-libs
module load r/r-4.2.3

# ---- directories ----
mkdir -p logs
mkdir -p mi_outputs

# ---- run the analysis ----
Rscript mi_ncds_imp_and_model_basic.R \
  ~/Scratch/Genetic_samp_with_aux_vars_for_imp.rds \
  ~/Scratch/mi_outputs
