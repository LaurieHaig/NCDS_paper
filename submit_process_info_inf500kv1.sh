#!/bin/bash -l
#$ -cwd
#$ -V
#$ -l h_rt=4:00:00
#$ -l mem=8G
#$ -pe smp 1
#$ -N NCDS_INFO
#$ -t 1-22            # job array indices (1 job per chromosome)
#$ -o logs/info_$TASK_ID_out.log
#$ -e logs/info_$TASK_ID_out.err

info_dir="infinium_500k_v1.1/"
working_dir="Scratch"


# Load modules if needed
module purge
module load r/r-4.2.3
module load bcftools

# Determine chromosome from the SGE_TASK_ID
CHR=${SGE_TASK_ID}

# File to process
INFO_FILE="$info_dir/chr${CHR}.info.gz"

# Run your R script
/usr/bin/time -v Rscript process_info.R "$INFO_FILE"


