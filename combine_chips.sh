#!/bin/bash -l
#$ -cwd
#$ -V
#$ -l h_rt=4:00:00
#$ -l mem=16G
#$ -pe smp 2
#$ -N MAKE_INFO

# OPTIONAL: Load R if your script is in R
module -f unload compilers mpi gcc-libs
module load r/r-4.2.3


# Run the script
Rscript combining_processed_info_files_across_chips.R