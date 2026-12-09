#!/bin/bash -l
#$ -S /bin/bash
#$ -l h_rt=02:00:00
#$ -l mem=5G
#$ -l tmpfs=5G
#$ -pe smp 32
#$ -N basic_geno_prep
#$ -wd ''
#$ -m be

export OMP_NUM_THREADS=1
export OPENBLAS_NUM_THREADS=1

## Set up job enviroment:
module -f unload compilers mpi gcc-libs
module load r/r-4.2.3

R --file=prep_hapmap3plus_impute.r --vanilla
